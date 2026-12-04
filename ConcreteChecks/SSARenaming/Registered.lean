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
    (adds : ResidualAddsMatch m s) :
    edge.success m s := by
  obtain ⟨witness⟩ := buildSSA_programRenaming built
  have static := buildSSA_static built
  exact ⟨structuralSuccess witness static.origins adds _ (fixtureRenaming_refines fixture), static.mutable⟩

theorem destructureSuccess : edge.inputInvariant destructureInput ∧
    edge.run destructureInput = .ok destructureOutput ∧ edge.outputInvariant destructureOutput ∧
    edge.success destructureInput destructureOutput :=
  ⟨destructureAdmitted, destructureBuilt.1, destructureBuilt.2,
    fixtureSuccess .destructure destructureBuilt.1 destructureAdds⟩

theorem residualSuccess : edge.inputInvariant residualInput ∧
    edge.run residualInput = .ok residualOutput ∧ edge.outputInvariant residualOutput ∧
    edge.success residualInput residualOutput :=
  ⟨residualAdmitted, residualBuilt.1, residualBuilt.2,
    fixtureSuccess .residual residualBuilt.1 residualAdds⟩

theorem edgeSuccess : edge.inputInvariant edgeInput ∧
    edge.run edgeInput = .ok edgeOutput ∧ edge.outputInvariant edgeOutput ∧ edge.success edgeInput edgeOutput :=
  ⟨edgeAdmitted, edgeBuilt.1, edgeBuilt.2,
    fixtureSuccess .reconciledEdge edgeBuilt.1 edgeAdds⟩


end ConcreteChecks.SSARenaming
