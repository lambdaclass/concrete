import Concrete.Core
import Concrete.Interfaces.SurfaceElaboration

namespace Concrete.Elab
open ConcreteSpec.Surface0

structure SourceSite where
  binding : ConcreteSpec.Var
  operator : Span

structure Output where
  located : ConcreteSpec.StageInterface.EarlyProgram
  sites : List SourceSite

def Output.program (out : Output) := out.located.eraseLocations

abbrev LocatedOutput := ConcreteSpec.StageInterface.EarlyProgram

def LocatedOutput.erase (out : LocatedOutput) : Output :=
  let sites := out.bindings.filterMap fun binding =>
    match binding.statement.e with
    | .atom _ => none
    | .add .. => some (⟨binding.statement.x, binding.operationSpan⟩ : SourceSite)
  ⟨out, sites⟩

end Concrete.Elab

-- Realize these equations in the defining module for their proof consumers.
#guard_msgs (drop info) in #print axioms Concrete.Elab.Output.program.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Elab.LocatedOutput.erase.eq_1
