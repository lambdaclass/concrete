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
    (fixture : Fixture m s) (built : edge.run m = .ok s)
    (origins : PreservesOrigins m.origins s.origins) (adds : ResidualAddsMatch m s)
    (mutability : s.mutableLocals = m.materializedMutableLocals) :
    edge.success m s := by
  obtain ⟨witness⟩ := buildSSA_programRenaming built
  exact ⟨structuralSuccess witness origins adds _ (fixtureRenaming_refines fixture), mutability⟩

theorem destructureSuccess : edge.inputInvariant destructureInput ∧
    edge.run destructureInput = .ok destructureOutput ∧ edge.outputInvariant destructureOutput ∧
    edge.success destructureInput destructureOutput :=
  ⟨destructureAdmitted, destructureBuilt.1, destructureBuilt.2,
    fixtureSuccess .destructure destructureBuilt.1 destructureOrigins destructureAdds rfl⟩

theorem residualSuccess : edge.inputInvariant residualInput ∧
    edge.run residualInput = .ok residualOutput ∧ edge.outputInvariant residualOutput ∧
    edge.success residualInput residualOutput :=
  ⟨residualAdmitted, residualBuilt.1, residualBuilt.2,
    fixtureSuccess .residual residualBuilt.1 residualOrigins residualAdds rfl⟩

theorem edgeSuccess : edge.inputInvariant edgeInput ∧
    edge.run edgeInput = .ok edgeOutput ∧ edge.outputInvariant edgeOutput ∧ edge.success edgeInput edgeOutput :=
  ⟨edgeAdmitted, edgeBuilt.1, edgeBuilt.2,
    fixtureSuccess .reconciledEdge edgeBuilt.1 edgeOrigins edgeAdds rfl⟩


end ConcreteChecks.SSARenaming
