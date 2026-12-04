import ConcreteChecks.SSARenaming.Destructure
import ConcreteChecks.SSARenaming.Residual
import ConcreteChecks.SSARenaming.Edge

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (profile low L base origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

private inductive Fixture : Mem → Output → Prop where
  | destructure : Fixture destructureInput destructureOutput
  | residual : Fixture residualInput residualOutput
  | reconciledEdge : Fixture edgeInput edgeOutput

private theorem fixtureRenaming_refines {m : Mem} {s : Output} (fixture : Fixture m s) :
    Refinement m s := by
  cases fixture
  · exact destructureRefines
  · exact residualRefines
  · exact edgeRefines

private theorem fixtureSuccess {m : Mem} {s : Output}
    (fixture : Fixture m s) (built : edge.run m = .ok s) :
    edge.success m s :=
  let facts := buildSSA_static built
  ⟨facts.buildsSSAWith (fixtureRenaming_refines fixture), facts.mutable⟩

theorem destructureSuccess : edge.inputInvariant destructureInput ∧
    edge.run destructureInput = .ok destructureOutput ∧ edge.outputInvariant destructureOutput ∧
    edge.success destructureInput destructureOutput :=
  ⟨destructureAdmitted, destructureBuilt.1, destructureBuilt.2,
    fixtureSuccess .destructure destructureBuilt.1⟩

theorem residualInitialPoint :
    InstructionPoint residualInput
      (residualOutput.regView (language := sliceLanguage slice0)).metaView
      (SSA.baseOf (language := sliceLanguage slice0) residualOutput residualInput.entry)
      (Concrete.Memory.SSARenamingCheck.CheckEnv.empty :
        Concrete.Memory.SSARenamingCheck.CheckEnv slice0).rho
      residualInput.entryState (residualOutput.regView (language := sliceLanguage slice0)).entryState := by
  obtain ⟨checked⟩ := buildSSA_renaming residualBuilt.1
  exact (initialInstructionPoint checked.static (checked.entry residualInput.entry (by decide))).1

theorem residualEntryPrologue
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice0)) residualInput) :
    let view := residualOutput.regView (language := sliceLanguage slice0)
    ∃ witness : RenamingWitness EarlyTy low.literal, ∃ q,
      view.Step view.entryState q ∧
      witness.blockMap (residualInput.entryState (language := sliceLanguage slice0)).block =
        some q.block ∧ q.instruction = 0 ∧
      InstructionPoint residualInput view.metaView
        (SSA.baseOf (language := sliceLanguage slice0) residualOutput residualInput.entry)
        (witness.entryRho (residualInput.entryState (language := sliceLanguage slice0)).block)
        residualInput.entryState q := by
  obtain ⟨checked⟩ := buildSSA_renaming residualBuilt.1
  exact ⟨checked.program.witnessOf residualInput.entry,
    entryPrologueStep checked.static (checked.entry residualInput.entry (by decide)) safe⟩

theorem residualSuccess : edge.inputInvariant residualInput ∧
    edge.run residualInput = .ok residualOutput ∧ edge.outputInvariant residualOutput ∧
    edge.success residualInput residualOutput :=
  ⟨residualAdmitted, residualBuilt.1, residualBuilt.2,
    fixtureSuccess .residual residualBuilt.1⟩

theorem edgeSuccess : edge.inputInvariant edgeInput ∧
    edge.run edgeInput = .ok edgeOutput ∧ edge.outputInvariant edgeOutput ∧ edge.success edgeInput edgeOutput :=
  ⟨edgeAdmitted, edgeBuilt.1, edgeBuilt.2,
    fixtureSuccess .reconciledEdge edgeBuilt.1⟩


end ConcreteChecks.SSARenaming
