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

/-- **The hosted entry is an initial state of a safe program.** Each junk entry (no entry graph or
block, or an entry block with parameters, whose PC is then past the end) is stuck. -/
theorem entry_initial_of_safe {memory : Memory lang profile}
    (hSafe : ProgramSafe (Memory.Execution (language := language)) memory) :
    memory.Initial (memEntryState memory) := by
  have hFin : (Memory.Execution (language := language)).finite memory (memEntryState memory) :=
    ⟨memEntryState memory, rfl, .nil _⟩
  have hStuck : (∀ blk, memory.blockAt (memEntryState memory) = some blk →
      blk.body.length < (memEntryState memory).instruction) → False := fun h =>
    hSafe _ ⟨hFin, fun n hn => step_none_of_past h (execution_step hn).2, fun o ho => by
      rw [execution_result_iff] at ho
      simp [memHostedResult, terminalObservation_none_of_past rfl h] at ho⟩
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

end Hosted

end Concrete.Memory.SSARenamingSpike
