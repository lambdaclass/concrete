import Concrete.Memory.SSARenamingInitial

/-!
# The SSA renaming refines `Memory` (IR1 spike, unsealed)

The program-level result of the spike, in `BuildsSSA`'s shape (target-semantics ruling (a), rd45
progress ruling).

- `ssaRenaming_simulation` (internal): the checkpoint simulation of `Memory.Execution` by
  `SpikeSSA.Execution`, with `related := SimState P` and `rank := simRank P`. `targetInitial` is
  `SimState.targetInitial`; `targetAdvance` is `SimState.advance` over `SpikeSSA.execution_step_iff`;
  `targetFinish` is `SimState.settle` with `trace_agree`.

The executions are read only through the access lemmas of `SSARenamingTarget`
(`SpikeSSA.execution_step_iff`, `SpikeSSA.execution_result_iff`, `Memory.execution_step_iff`,
`trace_agree`) and `SSARenamingHosted` (`execution_result_iff`).
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

section Refines

variable {mem : Memory lang profile} {ssa : SpikeSSA lang profile}

/-- **The program-level checkpoint simulation** (internal): related states are `SimState P`, the
rank is `simRank P`. -/
theorem ssaRenaming_simulation (H : SimHyps mem ssa) (P : ProgramRenaming mem ssa) :
    ∃ sim : CheckpointSimulation (Memory.Execution (language := language)) (SpikeSSA.Execution (language := language))
        (Memory.Execution (language := language)).result (SpikeSSA.Execution (language := language)).result mem ssa,
      sim.related = SimState P :=
  ⟨{ related := SimState P
     rank := simRank P
     targetInitial := fun _ hq => SimState.targetInitial H P hq
     targetAdvance := fun _ _ _ hFin _ hS hT => SimState.advance H hFin hS (SpikeSSA.execution_step_iff.mp hT)
     targetFinish := fun p q o hFin _ hS hRes => by
       have hR := SpikeSSA.execution_result_iff.mp hRes
       obtain ⟨p', hSteps, hEq, hS'⟩ := SimState.settle H hFin hS (by rw [hR]; exact Option.some_ne_none o)
       exact ⟨p', hSteps, execution_result_iff.mpr (hEq.trans hR), trace_agree hS'.pos.effectsEq hEq.symm⟩ },
    rfl⟩

end Refines

end Concrete.Memory.SSARenamingSpike
