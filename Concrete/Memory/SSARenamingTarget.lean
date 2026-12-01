import Concrete.Memory.SSARenamingEffects

/-!
# The target execution of the SSA renaming (IR1 spike, unsealed; DELETED OR RENAMED AT THE RESEAL)

Target-semantics ruling (a), structured. BuildsSSA's target is `SSA.Execution :=
BIR.registerExecution.onInput SSA.memoryView` (Contracts), the hosted execution of the register
view; reseal decisions 7 and 8 make the resealed `SSA.Execution` the execution of the spike's
carrier-generic register view, starting at `SpikeRegView.entryState`. Until the reseal:

- `hostedSem` (with `hostedTrace`) is a VERBATIM copy of Contracts' private `hostedExecution`
  (with `traceFor`), proofs included. Deleted at the reseal.
- `memory_execution_eq`, `ssa_execution_eq` pin it, by `rfl`, to the sealed `Memory.Execution` and
  `SSA.Execution`.
- `SpikeRegView.Execution` is `hostedSem` over the register view's own step, entry state and
  hosted result; `SpikeSSA.Execution` is it on the lowered program's register view.
- The ONLY access lemmas, which survive the reseal, one per semantics and kind:
  `SpikeSSA.execution_initial_iff` / `Memory.execution_initial_iff`, `SpikeSSA.execution_step_iff` /
  `Memory.execution_step_iff` (both plain: a hosted step is a raw step, through the private
  `hostedSem_step_iff`), `SpikeSSA.execution_result_iff` / `Memory.execution_result_iff`, and
  `trace_agree`. No proof outside this file unfolds `Memory.Execution`, `SpikeSSA.Execution`,
  `SpikeRegView.Execution` or `hostedSem`, so only this file's pins depend on Contracts' private
  definitions.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface
open Concrete.Contracts (Semantics TracePrefix ProcessEvent)

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Verbatim copy of Contracts' private `traceFor`. Deleted at the reseal. -/
def hostedTrace {A S E : Type}
    (effects : S → List E)
    (result : A → S → Option Concrete.Contracts.Observation)
    (a : A) (state : S) :
    List (ProcessEvent E) :=
  (effects state).map .effect ++
    ((result a state).map fun o => o.stderr.data.toList.map .stderr).getD []

/-- Verbatim copy of Contracts' private `hostedExecution`. Deleted at the reseal. -/
def hostedSem {A S E : Type} (effects : S → List E)
    (step : A → S → S → Prop)
    (start : A → S)
    (observe : A → S → Option Concrete.Contracts.Observation) :
    Semantics A E where
  State := S
  initial a state := state = start a
  initialized _ := ⟨_, rfl⟩
  step a state next :=
    observe a state = none ∧ step a state next ∧
      Concrete.Contracts.TracePrefix (hostedTrace effects observe a state) (hostedTrace effects observe a next)
  result a state result := observe a state = some result
  terminal _ _ _ h _ tick := by
    have impossible := h.symm.trans tick.1
    contradiction
  safe a state :=
    (observe a state).isSome = true ∨
    ∃ next, observe a state = none ∧ step a state next ∧
      Concrete.Contracts.TracePrefix (hostedTrace effects observe a state) (hostedTrace effects observe a next)
  trace := hostedTrace effects observe
  permitted _ _ := True
  resultTrace := by
    intro input state result h
    unfold hostedTrace
    rw [h]
    simp only [Option.map_some, Option.getD_some]
    have stderrExact : ∀ effects : List E, ∀ bytes : List UInt8,
        Concrete.Contracts.stderrBytes (effects.map ProcessEvent.effect ++ bytes.map ProcessEvent.stderr) = bytes := by
      intro effects bytes
      induction effects with
      | nil => induction bytes with
        | nil => rfl
        | cons b rest ih => exact congrArg (b :: ·) ih
      | cons _ _ ih => exact ih
    exact stderrExact _ _
  traceGrows _ _ _ tick := tick.2.2

/-- **The pin of the source**: the sealed `Memory.Execution` is `hostedSem` over `Memory`'s step,
entry state and hosted result. -/
theorem memory_execution_eq :
    (Memory.Execution : Semantics (Memory lang profile) language.operands.Event) =
      hostedSem (fun s : MemoryRegisters language profile => s.effects)
        (fun memory state next => memory.Step state next) memEntryState memHostedResult :=
  rfl

/-- **The pin of the sealed target**: `SSA.Execution` is `hostedSem` over the step with definitions
starting, on the decoded memory view. -/
theorem ssa_execution_eq :
    (SSA.Execution : Semantics (SSA lang profile) language.operands.Event) =
      (hostedSem (fun s : MemoryRegisters language profile => s.effects)
        (fun memory state next => memory.Step state next (startDefinitions := true)) memEntryState
        memHostedResult).onInput (SSA.memoryView (language := language)) :=
  rfl

/-- **The register view's hosted execution**: its own step, entry state (`entryState`, read
against `bodies`) and hosted result. -/
def SpikeRegView.Execution : Semantics (SpikeRegView lang profile) language.operands.Event :=
  hostedSem (fun s : MemoryRegisters language profile => s.effects) (fun rv s n => rv.Step s n)
    (fun rv => rv.entryState) (fun rv q => rv.hostedResult q)

/-- **The lowered program's execution**: the register view's, on its register view. -/
def SpikeSSA.Execution : Semantics (SpikeSSA lang profile) language.operands.Event :=
  SpikeRegView.Execution.onInput SpikeSSA.regView

/-! ## The access lemmas (they survive the reseal) -/

theorem SpikeSSA.execution_initial_iff {ssa : SpikeSSA lang profile} {q : MemoryRegisters language profile} :
    (SpikeSSA.Execution (language := language)).initial ssa q ↔ q = ssa.regView.entryState :=
  Iff.rfl

/-- **`Memory`'s hosted initial state is the public mirror of its entry state** (through
`memory_execution_eq`). -/
theorem Memory.execution_initial_iff {mem : Memory lang profile} {q : MemoryRegisters language profile} :
    (Memory.Execution (language := language)).initial mem q ↔ q = memEntryState mem :=
  Iff.rfl

/-- **A hosted step is a raw step** wherever a raw step only appends effects and steps only from a
state with no result: the other two conjuncts of the hosted step then hold. Private: the two plain
`execution_step_iff` lemmas below are the access surface. -/
private theorem hostedSem_step_iff {A S E : Type} {effects : S → List E}
    {step : A → S → S → Prop} {start : A → S}
    {observe : A → S → Option Concrete.Contracts.Observation}
    (hGrow : ∀ a s n, step a s n → ∃ l, effects n = effects s ++ l)
    (hNone : ∀ a s n, step a s n → observe a s = none) {a : A} {s n : S} :
    (hostedSem effects step start observe).step a s n ↔ step a s n := by
  refine ⟨fun h => h.2.1, fun h => ⟨hNone _ _ _ h, h, ?_⟩⟩
  obtain ⟨l, hl⟩ := hGrow _ _ _ h
  show TracePrefix (hostedTrace effects observe a s) (hostedTrace effects observe a n)
  unfold hostedTrace
  rw [hNone _ _ _ h, hl]
  exact ⟨l.map ProcessEvent.effect ++ ((observe a n).map fun o =>
    o.stderr.data.toList.map ProcessEvent.stderr).getD [], by simp⟩

/-- **The lowered program's hosted step is the register view's step.** -/
theorem SpikeSSA.execution_step_iff {ssa : SpikeSSA lang profile} {q q' : MemoryRegisters language profile} :
    (SpikeSSA.Execution (language := language)).step ssa q q' ↔ ssa.regView.Step q q' := by
  show (hostedSem (fun s : MemoryRegisters language profile => s.effects) (fun rv s n => rv.Step s n)
    (fun rv => rv.entryState) (fun rv q => rv.hostedResult q)).step ssa.regView q q' ↔ _
  refine hostedSem_step_iff ?_ ?_
  · intro _ _ _ h; exact SpikeRegView.step_effects h
  · intro _ _ _ h; exact SpikeRegView.hostedResult_none_of_step h

/-- **`Memory`'s hosted step is its step**, through `memory_execution_eq` (the `show` is that pin's
`rfl`; a `rw` with it cannot type its motive, as the state type depends on the semantics). -/
theorem Memory.execution_step_iff {mem : Memory lang profile} {p n : MemoryRegisters language profile} :
    (Memory.Execution (language := language)).step mem p n ↔ mem.Step p n := by
  show (hostedSem (fun s : MemoryRegisters language profile => s.effects)
    (fun memory state next => memory.Step state next) memEntryState memHostedResult).step mem p n ↔ _
  refine hostedSem_step_iff ?_ ?_
  · intro _ _ _ h; exact step_effects h
  · intro _ _ _ h; exact memHostedResult_none_of_step h

theorem SpikeSSA.execution_result_iff {ssa : SpikeSSA lang profile} {q : MemoryRegisters language profile}
    {o : Concrete.Contracts.Observation} :
    (SpikeSSA.Execution (language := language)).result ssa q o ↔ ssa.regView.hostedResult q = some o :=
  Iff.rfl

/-- **`Memory`'s hosted result is the public mirror of its result** (through
`memory_execution_eq`). -/
theorem Memory.execution_result_iff {mem : Memory lang profile} {q : MemoryRegisters language profile}
    {o : Concrete.Contracts.Observation} :
    (Memory.Execution (language := language)).result mem q o ↔ memHostedResult mem q = some o :=
  Iff.rfl

/-- **Traces agree** where the effects and the hosted results agree. -/
theorem trace_agree {mem : Memory lang profile} {ssa : SpikeSSA lang profile}
    {p q : MemoryRegisters language profile} (hEff : q.effects = p.effects)
    (hRes : ssa.regView.hostedResult q = memHostedResult mem p) :
    (Memory.Execution (language := language)).trace mem p =
      (SpikeSSA.Execution (language := language)).trace ssa q := by
  show hostedTrace (fun s : MemoryRegisters language profile => s.effects) memHostedResult mem p =
    hostedTrace (fun s : MemoryRegisters language profile => s.effects) (fun rv q => rv.hostedResult q)
      ssa.regView q
  simp only [hostedTrace, hEff, hRes]

end Concrete.Memory.SSARenamingSpike
