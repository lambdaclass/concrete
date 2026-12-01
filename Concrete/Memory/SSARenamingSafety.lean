import Concrete.Memory.SSARenamingTarget

/-!
# Source safety at reachable states (IR1 spike, unsealed)

What `ProgramSafe (Memory.Execution …)` gives at a reachable source state. `Memory.Execution` is
read only through the access lemmas of `SSARenamingTarget` (`Memory.execution_initial_iff`,
`Memory.execution_step_iff`, `Memory.execution_result_iff`).

- `Memory.step_of_safe`, `Memory.step_of_safe_of_observation`, `Memory.acts_of_safe`: a reachable
  state with no hosted result (no terminal observation; unexhausted) steps, or acts.
- **the initial bridge** (`entry_initial_of_safe`, `initial_of_safe`): the hosted entry state is a
  `Memory.Initial` state whenever `Memory.Execution` is safe. The hosted entry is junk when the entry
  graph or block is missing (no block at the PC) or when the entry block has parameters (the PC is
  then `body.length + 1`). Each junk start takes no step and observes nothing, so it is stuck, which
  a safe program excludes.
- **the converse return observation** (`terminalObservation_returned_converse`,
  `hostedResult_returned_converse`; rd12 gap 4): a reachable top-level-return `Memory` state cannot
  step (`step_ret_no_caller`), so a safe program has a result there, and the forward agreement
  identifies it with the register view's.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

section Safety

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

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
    hSafe p ⟨hFin, fun n hn => hNo ⟨n, Memory.execution_step_iff.mp hn⟩,
      fun o ho => by rw [Memory.execution_result_iff, hRes] at ho; cases ho⟩

/-- **The hosted entry is an initial state of a safe program.** Each junk entry (no entry graph or
block, or an entry block with parameters, whose PC is then past the end) is stuck. -/
theorem entry_initial_of_safe {memory : Memory lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) memory) :
    memory.Initial (memEntryState memory) := by
  have hFin : (Memory.Execution (language := language)).finite memory (memEntryState memory) :=
    ⟨memEntryState memory, Memory.execution_initial_iff.mpr rfl, .nil _⟩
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
  rw [Memory.execution_initial_iff.mp hI]; exact entry_initial_of_safe hSafe

/-- **`Memory.step_of_safe` at a state with no terminal observation**: no observation means no
hosted result (`memHostedResult_eq`). -/
theorem Memory.step_of_safe_of_observation {memory : Memory lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) memory)
    {p : MemoryRegisters language profile} (hFin : (Memory.Execution (language := language)).finite memory p)
    (hObs : memory.terminalObservation p = none) : ∃ n₀, memory.Step p n₀ :=
  Memory.step_of_safe hSafe hFin (by rw [memHostedResult_eq, hObs]; rfl)

/-- **A safe program acts at every reachable unexhausted state** (`Memory.step_of_safe`). -/
theorem Memory.acts_of_safe {memory : Memory lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) memory)
    {p : MemoryRegisters language profile} (hFin : (Memory.Execution (language := language)).finite memory p)
    (hNX : p.resourceExhausted = false) : memory.Acts p := by
  refine ⟨hNX, ?_⟩
  by_cases h : memHostedResult memory p = none
  · exact .inl (Memory.step_of_safe hSafe hFin h)
  · exact .inr h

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

end Safety

end Concrete.Memory.SSARenamingSpike
