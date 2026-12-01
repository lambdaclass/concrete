import Concrete.Memory.SSARenamingObservation

/-!
# The hosted execution of `Memory` (IR1 spike, unsealed)

`Memory.Execution` (Contracts) starts at a private `entryStateFor memory` and observes through a
private `hostedResultFor`. This file gives public mirrors of both, definitionally equal to the
sealed ones (`execution_initial_iff`, `execution_result_iff`), and relates them to the spike's
notions:

- **the initial bridge** (`entry_initial_of_safe`, `initial_of_safe`): the hosted entry state is a
  `Memory.Initial` state whenever `Memory.Execution` is safe. The hosted entry is junk when the entry
  graph or block is missing (no block at the PC) or when the entry block has parameters (the PC is
  then `body.length + 1`). Each junk start takes no step and observes nothing, so it is stuck, which
  a safe program excludes.
- **hosted results** (`hostedOf`, `memHostedResult_eq`, `SpikeRegView.hostedResult`): the hosted
  result is a function of the terminal observation and the trap origin read at the PC. Agreement
  for exhausted pairs, trap terminators, calls (the lowered call's origin, read at its PC shifted by
  the synthetic loads, is the source call's) and top-level returns (forward).
- **a register-view step observes nothing** (`SpikeRegView.terminalObservation_none_of_step`,
  `SpikeRegView.hostedResult_none_of_step`), the C3-side fact `targetFinish` needs.
- **the converse return observation, by source safety** (`terminalObservation_returned_converse`,
  `hostedResult_returned_converse`; rd12 gap 4): a reachable top-level-return `Memory` state cannot
  step (`step_ret_no_caller`), so a safe program has a result there, and the forward agreement
  identifies it with the register view's.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Hosted

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Public mirror of Contracts' private `entryStateFor memory` (arity 0), the start state of
`Memory.Execution`. -/
def memEntryState (memory : Memory lang profile) : MemoryRegisters language profile :=
  let graph := memory.graphAt memory.entry
  let id := (graph.map CFG.entry).getD ⟨0⟩
  let block := graph.bind (·.blocks.find? (·.id == id))
  let pc := (block.map fun block =>
    if block.params.length = 0 then 0 else block.body.length + 1).getD 0
  ⟨⟨memory.entry, id, pc, [], [], [], [], [], [], []⟩, Mem.Memory.empty, [], [], {}, 0, false⟩

/-- Public mirror of Contracts' private `hostedResultFor`, the result of `Memory.Execution`. A trap
reads its origin at the PC: the instruction's, or the trap terminator's. -/
def memHostedResult (memory : Memory lang profile) (state : MemoryRegisters language profile) :
    Option Concrete.Contracts.Observation := do
  match ← memory.terminalObservation state with
  | .returned status bytes => return .returned status bytes
  | .trapped status kind _ bytes =>
    let block ← memory.blockAt state
    let origin ← match block.body[state.instruction]? with
      | some op => some op.origin
      | none => match block.ending with
        | .trap _ origin => some origin
        | _ => none
    let site ← runtimeSite memory.project origin
    return .trapped status kind site bytes
  | .startupRefused status bytes => return .startupRefused status bytes
  | .resourceExhausted => return .resourceExhausted

theorem execution_initial_iff {memory : Memory lang profile} {q : MemoryRegisters language profile} :
    (Memory.Execution (language := language)).initial memory q ↔ q = memEntryState memory := Iff.rfl

theorem execution_result_iff {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {o : Concrete.Contracts.Observation} :
    (Memory.Execution (language := language)).result memory q o ↔ memHostedResult memory q = some o :=
  Iff.rfl

/-- A hosted step is a `Memory` step from a state that observes nothing. -/
theorem execution_step {memory : Memory lang profile} {q n : MemoryRegisters language profile}
    (h : (Memory.Execution (language := language)).step memory q n) :
    memHostedResult memory q = none ∧ memory.Step q n :=
  ⟨h.1, h.2.1⟩

/-! ## The initial bridge -/

/-- No outcome from a PC past the end of the block (or with no block). -/
theorem stepOutcome_none_of_past {memory : Memory lang profile} {q p : MemoryRegisters language profile}
    {ex sd : Bool} (h : ∀ blk, memory.blockAt q = some blk → blk.body.length < q.instruction) :
    ¬ memory.StepOutcome q p ex sd := by
  rintro ⟨blk, hB, hM⟩
  have hl := h blk hB
  rw [List.getElem?_eq_none (by omega)] at hM
  exact absurd hM.1 (by omega)

/-- No step from a PC past the end of the block (or with no block). -/
theorem step_none_of_past {memory : Memory lang profile} {q n : MemoryRegisters language profile}
    {sd : Bool} (h : ∀ blk, memory.blockAt q = some blk → blk.body.length < q.instruction) :
    ¬ memory.Step q n sd := by
  intro hS
  unfold Memory.Step at hS
  split at hS
  · exact hS
  split at hS
  · obtain ⟨_, p, hP⟩ := hS
    exact stepOutcome_none_of_past h hP
  · exact stepOutcome_none_of_past h hS

/-- No observation from an unexhausted PC past the end of the block (or with no block). -/
theorem terminalObservation_none_of_past {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (hEx : q.resourceExhausted = false)
    (h : ∀ blk, memory.blockAt q = some blk → blk.body.length < q.instruction) :
    memory.terminalObservation q = none := by
  unfold Memory.terminalObservation
  cases hB : memory.blockAt q with
  | none => simp [hEx]
  | some blk =>
    have hl := h blk hB
    have hne : q.instruction ≠ blk.body.length := by omega
    simp [hEx, List.getElem?_eq_none (by omega : blk.body.length ≤ q.instruction), hne]

/-- **A safe program steps where it has no hosted result** (the rd37 safety ruling's bridge,
option (i)). At a reachable state (`finite`) of a safe `Memory` program (`ProgramSafe`, the stage
hypothesis of `BehaviorRefinement`) with no hosted result, some `Memory` step exists: otherwise the
state is stuck. This is how a lift's `hSafe` premise is discharged inside `targetAdvance`, at the
related source state and at every state on a source run from it, which is reachable too. -/
theorem Memory.step_of_safe {memory : Memory lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) memory)
    {p : MemoryRegisters language profile} (hFin : (Memory.Execution (language := language)).finite memory p)
    (hRes : memHostedResult memory p = none) : ∃ n₀, memory.Step p n₀ :=
  Classical.byContradiction fun hNo =>
    hSafe p ⟨hFin, fun n hn => hNo ⟨n, (execution_step hn).2⟩,
      fun o ho => by rw [execution_result_iff, hRes] at ho; cases ho⟩

/-- **The hosted entry is an initial state of a safe program.** Each junk entry (no entry graph or
block, or an entry block with parameters, whose PC is then past the end) is stuck. -/
theorem entry_initial_of_safe {memory : Memory lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) memory) :
    memory.Initial (memEntryState memory) := by
  have hFin : (Memory.Execution (language := language)).finite memory (memEntryState memory) :=
    ⟨memEntryState memory, rfl, .nil _⟩
  have hStuck : (∀ blk, memory.blockAt (memEntryState memory) = some blk →
      blk.body.length < (memEntryState memory).instruction) → False := fun h => by
    obtain ⟨n, hn⟩ := Memory.step_of_safe hSafe hFin
      (by simp [memHostedResult, terminalObservation_none_of_past rfl h])
    exact step_none_of_past h hn
  cases hg : memory.graphAt memory.entry with
  | none =>
    exact (hStuck fun blk hb => by simp [Memory.blockAt, memEntryState, hg] at hb).elim
  | some g =>
    cases hf : g.blocks.find? (·.id == g.entry) with
    | none =>
      exact (hStuck fun blk hb => by simp [Memory.blockAt, memEntryState, hg, hf] at hb).elim
    | some blk =>
      by_cases hp : blk.params.length = 0
      · refine ⟨rfl, rfl, ⟨g, by simp [memEntryState, hg], by simp [memEntryState, hg]⟩,
          ⟨blk, by simp [Memory.blockAt, memEntryState, hg, hf], List.length_eq_zero_iff.mp hp⟩,
          by simp [memEntryState, hg, hf, List.length_eq_zero_iff.mp hp], rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
      · exact (hStuck fun b hb => by
          simp [Memory.blockAt, memEntryState, hg, hf] at hb
          subst hb
          have hp' : blk.params ≠ [] := fun h => hp (by rw [h]; rfl)
          simp [memEntryState, hg, hf, hp']).elim

/-- **Every hosted initial state of a safe program is a `Memory.Initial` state.** -/
theorem initial_of_safe {memory : Memory lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) memory)
    {q : MemoryRegisters language profile} (hI : (Memory.Execution (language := language)).initial memory q) :
    memory.Initial q := by
  rw [execution_initial_iff.mp hI]; exact entry_initial_of_safe hSafe

/-! ## Hosted results through the trap origin

`hostedOf` is the hosted result as a function of the terminal observation and the trap origin
(the origin is read only for a trap). `Memory`'s hosted result is `hostedOf` of its observation and
`memTrapOrigin` (`memHostedResult_eq`); the register view's is defined the same way over its own
observation and `SpikeRegView.trapOrigin`. Hosted agreement is then observation agreement plus
origin agreement. -/

/-- The hosted result of a terminal observation, with the trap origin read only for a trap. -/
def hostedOf (project : SourcePathSpan.Project) (obs : Option Observation) (origin : Option Origin) :
    Option Concrete.Contracts.Observation := do
  match ← obs with
  | .returned status bytes => return .returned status bytes
  | .trapped status kind _ bytes =>
    let origin ← origin
    let site ← runtimeSite project origin
    return .trapped status kind site bytes
  | .startupRefused status bytes => return .startupRefused status bytes
  | .resourceExhausted => return .resourceExhausted

theorem memHostedResult_eq (memory : Memory lang profile) (q : MemoryRegisters language profile) :
    memHostedResult memory q =
      hostedOf memory.project (memory.terminalObservation q) (memTrapOrigin memory q) := by
  unfold memHostedResult hostedOf memTrapOrigin
  cases memory.terminalObservation q with
  | none => rfl
  | some o =>
    cases o with
    | trapped =>
      cases memory.blockAt q with
      | none => rfl
      | some b =>
        simp only [bind, Option.bind]
        cases b.body[q.instruction]? with
        | some _ => rfl
        | none => cases b.ending <;> rfl
    | _ => rfl

/-- **`Memory.step_of_safe` at a state with no terminal observation**: no observation means no
hosted result (`memHostedResult_eq`). -/
theorem Memory.step_of_safe_of_observation {memory : Memory lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) memory)
    {p : MemoryRegisters language profile} (hFin : (Memory.Execution (language := language)).finite memory p)
    (hObs : memory.terminalObservation p = none) : ∃ n₀, memory.Step p n₀ :=
  Memory.step_of_safe hSafe hFin (by rw [memHostedResult_eq, hObs]; rfl)

/-- **The register view's hosted result**: `hostedOf` its terminal observation and its trap
origin, read from the lowered body at its own PC. -/
def SpikeRegView.hostedResult (rv : SpikeRegView lang profile) (q : MemoryRegisters language profile) :
    Option Concrete.Contracts.Observation :=
  hostedOf rv.metaView.project (rv.terminalObservation q) (rv.trapOrigin q)

/-- No register-view observation from an unexhausted PC past the end of the lowered body (or with
no body or no metadata block). -/
theorem SpikeRegView.terminalObservation_none_of_past {rv : SpikeRegView lang profile}
    {q : MemoryRegisters language profile} (hEx : q.resourceExhausted = false)
    (h : ∀ body blk, rv.bodyAt q.frame q.block = some body → rv.metaView.blockAt q = some blk →
      body.length < q.instruction) :
    rv.terminalObservation q = none := by
  unfold SpikeRegView.terminalObservation
  cases hB : rv.bodyAt q.frame q.block with
  | none => simp [hEx]
  | some body =>
    cases hBlk : rv.metaView.blockAt q with
    | none => simp [hEx]
    | some blk =>
      have hl := h body blk hB hBlk
      have hne : q.instruction ≠ body.length := by omega
      simp [hEx, List.getElem?_eq_none (by omega : body.length ≤ q.instruction), hne]

/-- **The register view's hosted entry is initial or stuck.** Either `entryState` is a
`SpikeRegView.Initial` state, or it takes no step and has no hosted result (no entry graph, block or
lowered body, or an entry block with parameters, whose PC is then past the end of its lowered
body). This is the bridge `entry_initial_of_safe` draws for `Memory`, read against `bodies`. -/
theorem SpikeRegView.entryState_initial_or_stuck (rv : SpikeRegView lang profile) :
    rv.Initial rv.entryState ∨
      ((∀ n, ¬ rv.Step rv.entryState n) ∧ rv.hostedResult rv.entryState = none) := by
  have hStuck : (∀ body blk, rv.bodyAt rv.entryState.frame rv.entryState.block = some body →
      rv.metaView.blockAt rv.entryState = some blk → body.length < rv.entryState.instruction) →
      (∀ n, ¬ rv.Step rv.entryState n) ∧ rv.hostedResult rv.entryState = none := fun h =>
    ⟨fun _ => SpikeRegView.step_none_of_past h,
      by simp [SpikeRegView.hostedResult, hostedOf, SpikeRegView.terminalObservation_none_of_past rfl h]⟩
  cases hg : rv.metaView.graphAt rv.metaView.entry with
  | none =>
    exact .inr (hStuck fun _ _ _ hb => by simp [Memory.blockAt, SpikeRegView.entryState, hg] at hb)
  | some g =>
    cases hf : g.blocks.find? (·.id == g.entry) with
    | none =>
      exact .inr (hStuck fun _ _ _ hb => by simp [Memory.blockAt, SpikeRegView.entryState, hg, hf] at hb)
    | some blk =>
      by_cases hp : blk.params.length = 0
      · cases hbd : rv.bodyAt rv.metaView.entry g.entry with
        | none =>
          exact .inr (hStuck fun _ _ hb _ => by simp [SpikeRegView.entryState, hg, hbd] at hb)
        | some body =>
          refine .inl ⟨⟨rfl, rfl, ⟨g, by simp [SpikeRegView.entryState, hg], by simp [SpikeRegView.entryState, hg]⟩,
            ⟨blk, by simp [Memory.blockAt, SpikeRegView.entryState, hg, hf], List.length_eq_zero_iff.mp hp⟩,
            by simp [SpikeRegView.entryState, hg, hf, List.length_eq_zero_iff.mp hp],
            rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩,
            body, by simp [SpikeRegView.entryState, hg, hbd]⟩
      · refine .inr (hStuck fun b _ hb _ => ?_)
        have hp' : blk.params ≠ [] := fun h => hp (by rw [h]; rfl)
        simp [SpikeRegView.entryState, hg] at hb
        simp [SpikeRegView.entryState, hg, hf, hp', hb]

/-- **Hosted results agree** when the observations, the trap origins and the projects agree. -/
theorem hostedResult_agree_of {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {q q' : MemoryRegisters language profile} (hProj : rv.metaView.project = mem.project)
    (hObs : rv.terminalObservation q' = mem.terminalObservation q)
    (hOrig : rv.trapOrigin q' = memTrapOrigin mem q) :
    rv.hostedResult q' = memHostedResult mem q := by
  rw [memHostedResult_eq, SpikeRegView.hostedResult, hProj, hObs, hOrig]

/-- **Exhausted pairs agree**: both report `.resourceExhausted`. -/
theorem hostedResult_exhausted_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {q q' : MemoryRegisters language profile} (h : ExhaustedRel q q') :
    rv.hostedResult q' = memHostedResult mem q := by
  rw [memHostedResult_eq, SpikeRegView.hostedResult, h.observation_agree (mem := mem)]
  simp [hostedOf, Memory.terminalObservation, h.exhausted]

/-- **Trap terminators agree** in the hosted result (same observation, origin and project). -/
theorem hostedResult_trap_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) {rho : Rho language.operands.Ty lang.literal}
    {stk : List (SavedFrame lang)} {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] stk q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {kind : TrapKind} {origin : Origin} (hEnd : srcM.ending = .trap kind origin) :
    ssa.regView.hostedResult q' = memHostedResult mem q :=
  hostedResult_agree_of P.projectEq (terminalObservation_trap_agree P hPR hBlk hPC hEnd)
    (trapOrigin_end_agree P hPR hBlk hPC)

/-- **Calls agree** in the hosted result: after any run of the call's synthetic loads, the lowered
call (at its shifted PC) reads the source call's origin, so a call trap reports the same site. -/
theorem hostedResult_call_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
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
    ∃ loads : List (RegOp (SpikeSSAInst lang) (SyntheticInst lang)),
      ∀ q'L, ExecSyntheticLoads ssa.regView (ssa.baseOf q.frame) loads q' q'L →
        ssa.regView.hostedResult q'L = memHostedResult mem q := by
  obtain ⟨loads, h⟩ := terminalObservation_call_agree P hForm hPR hBlk hOp hPP hReady hEx hWF hWF'
  exact ⟨loads, fun q'L hE => hostedResult_agree_of P.projectEq (h q'L hE).1 (h q'L hE).2⟩

/-- **Top-level returns agree** in the hosted result (forward): when `Memory` reports a result at a
top-level `.ret`, the register view reports the same one. Side conditions as for
`terminalObservation_returned_agree`. -/
theorem hostedResult_returned_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hPR : ProgRel mem ssa P rho [] [] [] q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {ty : language.operands.Ty} {op : MemoryRead language.operands.Ty lang.literal ty}
    (hEnd : srcM.ending = .ret (some ⟨ty, op⟩)) (hReady : VirtualReadReady mem q op)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    {o : Concrete.Contracts.Observation} (hRes : memHostedResult mem q = some o) :
    ssa.regView.hostedResult q' = some o := by
  rw [memHostedResult_eq] at hRes
  cases hObs : mem.terminalObservation q with
  | none => rw [hObs] at hRes; cases hRes
  | some ob =>
    have hAgree := terminalObservation_returned_agree P hForm hPR hBlk hPC hEnd hReady hWF hWF' hObs
    rw [← hRes, hostedResult_agree_of P.projectEq (hAgree.trans hObs.symm)
      (trapOrigin_end_agree P hPR hBlk hPC), memHostedResult_eq]

/-! ## A step observes nothing; the converse return observation by safety -/

/-- A successful instruction step has no instruction trap: an `.op` read its arguments and found
no residual trap, and a `.call` checks it explicitly. -/
theorem instructionTrap_none_of_step {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {logical sd ex : Bool} {inst : MemoryInst lang}
    (h : memory.InstructionStepWith s n logical sd inst ex) : memory.instructionTrap s inst = none := by
  cases inst with
  | op _ _ _ _ _ =>
    obtain ⟨values, afterReads, -, -, -, -, -, hRead, hTrap, -⟩ := h
    simp only [Memory.instructionTrap, hRead, bind, Option.bind]
    exact hTrap
  | call callee dst args checks => exact h.1
  | _ => rfl

/-- A terminator that steps observes nothing: a jump or branch never observes, a return that steps
has a caller (`Memory.Return`), so it is not a top-level return, and a trap or `.invalid` does not
step. -/
theorem controlStep_no_observation {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    {ending : MemoryTerm lang} {ex : Bool} (h : memory.ControlStep s n ending ex) :
    s.callers ≠ [] ∨ (∀ v, ending ≠ .ret v) ∧ (∀ k o, ending ≠ .trap k o) := by
  cases ending with
  | ret v =>
    obtain ⟨c, rest, -, -, -, hcs, -⟩ := h
    exact Or.inl (by rw [hcs]; exact List.cons_ne_nil _ _)
  | trap _ _ => exact h.elim
  | invalid => exact h.elim
  | jump _ => exact Or.inr ⟨fun _ h => (nomatch h), fun _ _ h => (nomatch h)⟩
  | branch _ _ _ => exact Or.inr ⟨fun _ h => (nomatch h), fun _ _ h => (nomatch h)⟩

/-- **A register-view step observes nothing.** An exhausted state does not step; a synthetic op
never observes; a located instruction that steps has no instruction trap; a terminator that steps
is a jump, a branch, or a return with a caller. -/
theorem SpikeRegView.terminalObservation_none_of_step {rv : SpikeRegView lang profile}
    {s n : MemoryRegisters language profile} (h : rv.Step s n) : rv.terminalObservation s = none := by
  have key : ∀ {ex : Bool} {p : MemoryRegisters language profile}, s.resourceExhausted = false →
      rv.StepOutcome s p ex → rv.terminalObservation s = none := by
    intro ex p hEx ⟨body, blk, hBody, hBlk, hM⟩
    unfold SpikeRegView.terminalObservation
    simp only [hEx, hBody, hBlk, Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
    cases hOp : body[s.instruction]? with
    | some op =>
      rw [hOp] at hM
      cases op with
      | located o inst =>
        simp only [instructionTrap_none_of_step (show rv.metaView.InstructionStepWith s p false true inst ex from hM)]
      | synthetic _ _ => rfl
    | none =>
      rw [hOp] at hM
      obtain ⟨hLen, hCtl⟩ := hM
      simp only [hLen, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
      rcases controlStep_no_observation hCtl with hC | ⟨hR, hT⟩
      · cases hE : blk.ending with
        | ret v =>
          cases v with
          | none => rfl
          | some x =>
            have : s.callers.isEmpty = false := by
              cases hcs : s.callers with
              | nil => exact absurd hcs hC
              | cons _ _ => rfl
            simp [this]
        | trap k o => rw [hE] at hCtl; exact hCtl.elim
        | _ => rfl
      · cases hE : blk.ending with
        | ret v => exact absurd hE (hR v)
        | trap k o => exact absurd hE (hT k o)
        | _ => rfl
  unfold SpikeRegView.Step at h
  split at h
  · exact h.elim
  rename_i hEx
  have hEx' : s.resourceExhausted = false := by simpa using hEx
  split at h
  · obtain ⟨-, p, hP⟩ := h
    exact key hEx' hP
  · exact key hEx' h

/-- The register view's hosted result is `none` at a state that steps. -/
theorem SpikeRegView.hostedResult_none_of_step {rv : SpikeRegView lang profile}
    {s n : MemoryRegisters language profile} (h : rv.Step s n) : rv.hostedResult s = none := by
  simp [SpikeRegView.hostedResult, hostedOf, SpikeRegView.terminalObservation_none_of_step h]

/-- The register view's hosted result is `none` where it observes nothing. -/
theorem SpikeRegView.hostedResult_none_of_observation {rv : SpikeRegView lang profile}
    {s : MemoryRegisters language profile} (h : rv.terminalObservation s = none) :
    rv.hostedResult s = none := by
  simp [SpikeRegView.hostedResult, hostedOf, h]

/-- **A `Memory` step observes nothing**, as for the register view
(`SpikeRegView.terminalObservation_none_of_step`): an exhausted state does not step, an instruction
that steps has no instruction trap, and a terminator that steps is a jump, a branch, or a return
with a caller. -/
theorem Memory.terminalObservation_none_of_step {memory : Memory lang profile}
    {s n : MemoryRegisters language profile} (h : memory.Step s n) : memory.terminalObservation s = none := by
  have key : ∀ {ex : Bool} {p : MemoryRegisters language profile}, s.resourceExhausted = false →
      memory.StepOutcome s p ex → memory.terminalObservation s = none := by
    intro ex p hEx ⟨blk, hBlk, hM⟩
    unfold Memory.terminalObservation
    simp only [hEx, hBlk, Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
    cases hOp : blk.body[s.instruction]? with
    | some op =>
      rw [hOp] at hM
      simp only [instructionTrap_none_of_step hM]
    | none =>
      rw [hOp] at hM
      obtain ⟨hLen, hCtl⟩ := hM
      simp only [hLen, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
      rcases controlStep_no_observation hCtl with hC | ⟨hR, hT⟩
      · cases hE : blk.ending with
        | ret v =>
          cases v with
          | none => rfl
          | some x =>
            have : s.callers.isEmpty = false := by
              cases hcs : s.callers with
              | nil => exact absurd hcs hC
              | cons _ _ => rfl
            simp [this]
        | trap k o => rw [hE] at hCtl; exact hCtl.elim
        | _ => rfl
      · cases hE : blk.ending with
        | ret v => exact absurd hE (hR v)
        | trap k o => exact absurd hE (hT k o)
        | _ => rfl
  unfold Memory.Step at h
  split at h
  · exact h.elim
  rename_i hEx
  have hEx' : s.resourceExhausted = false := by simpa using hEx
  split at h
  · obtain ⟨-, p, hP⟩ := h
    exact key hEx' hP
  · exact key hEx' h

/-- **A quiet register-view state is not a result**: unexhausted, at a synthetic op, at a located
instruction with no instruction trap (anything but an `.op` or a `.call`), or at a block end that
jumps, branches, or returns to a caller. -/
theorem SpikeRegView.terminalObservation_quiet {rv : SpikeRegView lang profile}
    {q : MemoryRegisters language profile} (hX : q.resourceExhausted = false)
    {body : List (MemoryViewOp lang)} {blk : MemoryBlock lang}
    (hB : rv.bodyAt q.frame q.block = some body) (hK : rv.metaView.blockAt q = some blk)
    (hI : (∃ site synth, body[q.instruction]? = some (.synthetic site synth)) ∨
      (∃ origin inst, body[q.instruction]? = some (.located origin inst) ∧
        ∀ t, rv.metaView.instructionTrap t inst = none) ∨
      (q.instruction = body.length ∧ ((∃ e, blk.ending = .jump e) ∨
        (∃ t y n, blk.ending = .branch t y n) ∨ (∃ v, blk.ending = .ret v ∧ q.callers ≠ [])))) :
    rv.terminalObservation q = none := by
  unfold SpikeRegView.terminalObservation
  simp only [hX, Bool.false_eq_true, ↓reduceIte, hB, hK, Option.bind_eq_bind, Option.bind_some]
  rcases hI with ⟨site, synth, hOp⟩ | ⟨origin, inst, hOp, hT⟩ | ⟨hPC, ⟨e, hEnd⟩ | ⟨t, y, n, hEnd⟩ | ⟨v, hEnd, hC⟩⟩
  · simp only [hOp]
  · simp [hOp, hT]
  · simp [hPC, hEnd]
  · simp [hPC, hEnd]
  · have hE : q.callers.isEmpty = false := by
      cases hcs : q.callers with
      | nil => exact absurd hcs hC
      | cons _ _ => rfl
    cases v with
    | none => simp [hPC, hEnd]
    | some x => simp [hPC, hEnd, hE]

/-- `Memory`'s hosted result is `none` at a state that steps. -/
theorem memHostedResult_none_of_step {memory : Memory lang profile}
    {s n : MemoryRegisters language profile} (h : memory.Step s n) : memHostedResult memory s = none := by
  simp [memHostedResult_eq, hostedOf, Memory.terminalObservation_none_of_step h]

/-- **A source with a hosted result at an instruction traps there**: an unexhausted state at an
instruction observes only its instruction trap. -/
theorem instructionTrap_of_result {memory : Memory lang profile} {q : MemoryRegisters language profile}
    (hX : q.resourceExhausted = false) {blk : MemoryBlock lang} (hB : memory.blockAt q = some blk)
    {op : LocatedOp (MemoryInst lang)} (hOp : blk.body[q.instruction]? = some op)
    (h : memHostedResult memory q ≠ none) : memory.instructionTrap q op.instruction ≠ none := by
  intro hT; apply h
  simp [memHostedResult_eq, hostedOf, Memory.terminalObservation, hX, hB, hOp, hT]

/-- A state that steps is not exhausted. -/
theorem Memory.not_exhausted_of_step {memory : Memory lang profile} {s n : MemoryRegisters language profile}
    (h : memory.Step s n) : s.resourceExhausted = false := by
  cases hX : s.resourceExhausted with
  | false => rfl
  | true => unfold Memory.Step at h; rw [hX] at h; exact h.elim

/-- **A stepping source against a quiet located target instruction**: both hosted results are
`none` (`memHostedResult_none_of_step`, `SpikeRegView.terminalObservation_quiet`). -/
theorem hostedResult_quiet_agree {mem : Memory lang profile} {rv : SpikeRegView lang profile}
    {q n s : MemoryRegisters language profile} (hS : mem.Step q n) (hX : s.resourceExhausted = false)
    {body : List (MemoryViewOp lang)} (hB : rv.bodyAt s.frame s.block = some body)
    {blk : MemoryBlock lang} (hK : rv.metaView.blockAt s = some blk) {origin : Origin} {inst : MemoryInst lang}
    (hOp : body[s.instruction]? = some (.located origin inst)) (hT : ∀ t, rv.metaView.instructionTrap t inst = none) :
    rv.hostedResult s = memHostedResult mem q := by
  rw [memHostedResult_none_of_step hS]
  exact SpikeRegView.hostedResult_none_of_observation
    (SpikeRegView.terminalObservation_quiet hX hB hK (.inr (.inl ⟨origin, inst, hOp, hT⟩)))

/-! ## The source acts (rd42 observing ruling) -/

/-- **The source acts at `q`**: it is not exhausted, and it steps or has a hosted result. This is
what `ProgRel.liftStep` needs of the source; a safe program acts at every reachable unexhausted
state (`Memory.acts_of_safe`). The exhausted pair is handled outside the lifts (exhausted
agreement). -/
def _root_.Concrete.Interfaces.Memory.Acts (memory : Memory lang profile)
    (q : MemoryRegisters language profile) : Prop :=
  q.resourceExhausted = false ∧ ((∃ n, memory.Step q n) ∨ memHostedResult memory q ≠ none)

/-- **A safe program acts at every reachable unexhausted state** (`Memory.step_of_safe`). -/
theorem Memory.acts_of_safe {memory : Memory lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) memory)
    {p : MemoryRegisters language profile} (hFin : (Memory.Execution (language := language)).finite memory p)
    (hNX : p.resourceExhausted = false) : memory.Acts p := by
  refine ⟨hNX, ?_⟩
  by_cases h : memHostedResult memory p = none
  · exact .inl (Memory.step_of_safe hSafe hFin h)
  · exact .inr h

/-- A source that steps acts. -/
theorem Memory.acts_of_step {memory : Memory lang profile} {p n : MemoryRegisters language profile}
    (h : memory.Step p n) : memory.Acts p :=
  ⟨Memory.not_exhausted_of_step h, .inl ⟨n, h⟩⟩

/-- A source that acts and has no hosted result steps. -/
theorem _root_.Concrete.Interfaces.Memory.Acts.step {memory : Memory lang profile} {p : MemoryRegisters language profile}
    (h : memory.Acts p) (hR : memHostedResult memory p = none) : ∃ n, memory.Step p n :=
  h.2.resolve_right fun h' => h' hR

/-- A source that acts and observes nothing steps (`memHostedResult_eq`). -/
theorem _root_.Concrete.Interfaces.Memory.Acts.step_of_observation {memory : Memory lang profile} {p : MemoryRegisters language profile}
    (h : memory.Acts p) (hObs : memory.terminalObservation p = none) : ∃ n, memory.Step p n :=
  Memory.Acts.step h (by simp [memHostedResult_eq, hostedOf, hObs])

/-- A top-level return does not step: `Memory.Return` needs a caller, in the exhausting outcome
too. -/
theorem step_ret_no_caller {mem : Memory lang profile} {q n : MemoryRegisters language profile}
    {srcM : MemoryBlock lang} (hBlk : blockOf mem q.frame q.block = some srcM)
    (hPC : q.instruction = srcM.body.length) {v : Option (Sigma (MemoryRead language.operands.Ty lang.literal))}
    (hEnd : srcM.ending = .ret v) (hC : q.callers = []) : ¬ mem.Step q n := by
  have key : ∀ {ex : Bool} {p : MemoryRegisters language profile}, ¬ mem.StepOutcome q p ex := by
    rintro ex p ⟨blk, hB, hM⟩
    rw [blockAt_eq_blockOf, hBlk] at hB
    cases Option.some.inj hB
    rw [hPC, List.getElem?_eq_none (Nat.le_refl _)] at hM
    have hCtl := hM.2
    rw [hEnd] at hCtl
    obtain ⟨c, rest, -, -, -, hcs, -⟩ := hCtl
    rw [hC] at hcs; cases hcs
  intro hS
  unfold Memory.Step at hS
  split at hS
  · exact hS
  split at hS
  · obtain ⟨-, p, hP⟩ := hS; exact key hP
  · exact key hS

/-- **The converse return observation, by source safety (rd12 gap 4).** At a top-level `.ret`
related by `ProgRel` with an empty stack, a reachable `Memory` state cannot step (no caller), so a
safe `Memory` program has a result there; that is an observation, and the forward agreement
(`terminalObservation_returned_agree`) makes it the register view's. Since `terminalObservation` is
a function, any register-view observation there is `Memory`'s. No reverse read or reverse ends
lemma is needed. -/
theorem terminalObservation_returned_converse {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) mem)
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hFin : (Memory.Execution (language := language)).finite mem q)
    (hPR : ProgRel mem ssa P rho [] [] [] q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {ty : language.operands.Ty} {op : MemoryRead language.operands.Ty lang.literal ty}
    (hEnd : srcM.ending = .ret (some ⟨ty, op⟩)) (hReady : VirtualReadReady mem q op)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    {o : Observation} (hObs' : ssa.regView.terminalObservation q' = some o) :
    mem.terminalObservation q = some o := by
  obtain ⟨hC, -⟩ : q.callers = [] ∧ q'.callers = [] := by
    have hCallers := hPR.2
    generalize q.callers = L at hCallers
    generalize q'.callers = L' at hCallers
    cases hCallers; exact ⟨rfl, rfl⟩
  cases hObs : mem.terminalObservation q with
  | some ob =>
    have := terminalObservation_returned_agree P hForm hPR hBlk hPC hEnd hReady hWF hWF' hObs
    rw [hObs'] at this; exact this.symm
  | none =>
    obtain ⟨n, hn⟩ := Memory.step_of_safe_of_observation hSafe hFin hObs
    exact (step_ret_no_caller hBlk hPC hEnd hC hn).elim

/-- **Hosted form of the converse**: a register-view hosted result at a top-level return is
`Memory`'s. -/
theorem hostedResult_returned_converse {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) mem)
    (P : ProgramRenaming mem ssa) (hForm : ssa.Formed) {rho : Rho language.operands.Ty lang.literal}
    {q q' : MemoryRegisters language profile}
    (hFin : (Memory.Execution (language := language)).finite mem q)
    (hPR : ProgRel mem ssa P rho [] [] [] q q') {srcM : MemoryBlock lang}
    (hBlk : blockOf mem q.frame q.block = some srcM) (hPC : q.instruction = srcM.body.length)
    {ty : language.operands.Ty} {op : MemoryRead language.operands.Ty lang.literal ty}
    (hEnd : srcM.ending = .ret (some ⟨ty, op⟩)) (hReady : VirtualReadReady mem q op)
    (hWF : mem.StateWF q) (hWF' : ssa.regView.metaView.StateWF q')
    {o : Concrete.Contracts.Observation} (hRes' : ssa.regView.hostedResult q' = some o) :
    memHostedResult mem q = some o := by
  cases hObs' : ssa.regView.terminalObservation q' with
  | none => simp [SpikeRegView.hostedResult, hostedOf, hObs'] at hRes'
  | some ob =>
    have hObs := terminalObservation_returned_converse hSafe P hForm hFin hPR hBlk hPC hEnd hReady
      hWF hWF' hObs'
    rw [← hRes', hostedResult_agree_of P.projectEq (hObs'.trans hObs.symm)
      (trapOrigin_end_agree P hPR hBlk hPC)]

end Hosted

end Concrete.Memory.SSARenamingSpike
