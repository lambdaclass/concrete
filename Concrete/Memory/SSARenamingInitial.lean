import Concrete.Memory.SSARenamingAdvance
import Concrete.Memory.SSARenamingTarget

/-!
# The initial states of the program-level simulation (IR1 spike, unsealed)

- `entry_agree_of_safe`: under source safety (`ProgramSafe`, the hypothesis of
  `BehaviorRefinement`), the register view's hosted entry state is `Memory`'s, and it is a
  register-view initial state (`SpikeRegView.Initial`, read against `bodies`). Safety makes the
  `Memory` entry a `Memory.Initial` state (`entry_initial_of_safe`): the entry graph and block exist
  and the entry block has no parameters. The entry clause (`EntryRenames`) then gives the register
  view the same entry function and block with no parameters (its parameters are the `Memory`
  entry's, slot by slot), so both entry states are the same empty state at PC 0; the entry block's
  lowered body comes from the entry's point relation (`PointRel.entry`).
- `SimState.initial`: the two entry states are related by the program-level simulation's explicit
  related state, every component from its own initial lemma.
- `SimState.targetInitial`: the `targetInitial` core over `SpikeSSA.Execution` and
  `Memory.Execution`, through the access lemma `SpikeSSA.execution_initial_iff` only.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

section Initial

variable {mem : Memory lang profile} {ssa : SpikeSSA lang profile}

/-- **Entry agreement.** Under source safety, the register view's hosted entry state is `Memory`'s
hosted entry state, and it is a register-view initial state: the same entry function and block
(header agreement and the entry clause), no entry parameters on either side (safety excludes them
on `Memory`'s, and the entry clause carries the parameters slot by slot), PC 0 and the empty state,
with the entry block's lowered body present in `bodies`. -/
theorem entry_agree_of_safe (P : ProgramRenaming mem ssa)
    (hSafe : ProgramSafe (Memory.Execution (language := language)) mem) :
    ssa.regView.entryState = memEntryState mem ∧ ssa.regView.Initial (memEntryState mem) := by
  obtain ⟨hF, hC, ⟨g, hg, hgE⟩, ⟨blk, hBlk, hPar⟩, hPC, hRest⟩ := entry_initial_of_safe hSafe
  obtain ⟨g0, g', entryM, entryR, slots, hg0, hg', hEq, hfM, hfR, hpM, hpR, -, -, -, hMap, -⟩ :=
    P.entries mem.entry g hg
  cases hg.symm.trans hg0
  have hBlkM : blockOf mem mem.entry g.entry = some entryM := blockOf_of_find hg hfM
  rw [blockAt_eq_blockOf, ← hgE] at hBlk
  cases hBlk.symm.trans hBlkM
  have hSlots : slots = [] := List.map_eq_nil_iff.mp (hpM.symm.trans hPar)
  subst hSlots
  have hParR : entryR.params = [] := by rw [hpR]; rfl
  have hE : ssa.regView.entryState = memEntryState mem := by
    simp [SpikeRegView.entryState, memEntryState, P.entryEq, hg', hEq, hfR, hParR, hg0, hfM, hPar]
  refine ⟨hE, ⟨hF.trans P.entryEq.symm, hC, ⟨g', ?_, ?_⟩, ⟨entryR, ?_, hParR⟩, hPC, hRest⟩, ?_⟩
  · exact hF ▸ hg'
  · exact hEq.trans hgE
  · rw [blockAt_eq_blockOf, ← hgE]; exact blockOf_of_find (hF ▸ hg') (hEq ▸ hfR)
  · obtain ⟨-, _, _, _, _, _, _, _, -, -, hLook, -⟩ :=
      PointRel.entry P (f := (memEntryState mem).toMemoryFrame) (f' := (memEntryState mem).toMemoryFrame)
        rfl hgE.symm rfl hBlkM hMap hgE.symm hPC hPC
    exact ⟨_, SpikeSSA.bodyAt_of_blocksOf hLook⟩

/-- **The initial related state.** Under source safety, the two hosted entry states (equal by
`entry_agree_of_safe`) are related by `SimState`: at a checkpoint (`initial_progRel`, under the
entry map and the empty ghost stack), with each side's physical-step invariant
(`Memory.StateWF.initial`) and heap layer (`StateCore`, `ResidentHandles.initial`) and the source's
certificate bound (`CertBound.initial`). -/
theorem SimState.initial (P : ProgramRenaming mem ssa) (hDB : mem.DefinitelyBound)
    (hSafe : ProgramSafe (Memory.Execution (language := language)) mem) :
    SimState P (memEntryState mem) ssa.regView.entryState := by
  obtain ⟨hE, hInitR⟩ := entry_agree_of_safe P hSafe
  rw [hE]
  obtain ⟨_, _, hI, hPR⟩ := initial_progRel P hInitR
  have hWF := Memory.StateWF.initial hI
  have hWF' := Memory.StateWF.initial hInitR.1
  have hEmpty : (memEntryState mem).materialized = [] ∧ (memEntryState mem).bytes = Mem.Memory.empty ∧
      (memEntryState mem).callers = [] := by
    obtain ⟨_, hC, _, _, _, _, hM, _, _, _, hB, _⟩ := hI
    exact ⟨hM, hB, hC⟩
  exact ⟨.rel hPR, hWF, hWF.core, ResidentHandles.initial hEmpty, hWF', hWF'.core,
    ResidentHandles.initial hEmpty, CertBound.initial hDB hI⟩

/-- **The `targetInitial` core**, in `CheckpointSimulation`'s shape over the stage's executions:
every initial state of `SpikeSSA.Execution` (the register view's hosted entry state) has a related
initial state of `Memory.Execution` (`Memory`'s hosted entry state, `SimState.initial`). It reads
the target execution only through `SpikeSSA.execution_initial_iff`. -/
theorem SimState.targetInitial (H : SimHyps mem ssa) (P : ProgramRenaming mem ssa)
    {q : MemoryRegisters language profile} (hq : (SpikeSSA.Execution (language := language)).initial ssa q) :
    ∃ p, (Memory.Execution (language := language)).initial mem p ∧ SimState P p q := by
  rw [SpikeSSA.execution_initial_iff.mp hq]
  exact ⟨memEntryState mem, Memory.execution_initial_iff.mpr rfl, SimState.initial P H.db H.safe⟩

end Initial

end Concrete.Memory.SSARenamingSpike
