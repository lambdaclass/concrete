import ConcreteSpec.Spec.Slice0SmallStep
import ConcreteSpec.Spec.Slice0Diagnostics

namespace ConcreteSpec.Slice0Source

open Core.SourcePathSpan (Project)

/-- The hosted result of source execution, before runtime diagnostic formatting. -/
inductive SourceResult where
  | returned (status : UInt8)
  | overflow (status : UInt8) (position : Nat) (path : String) (line column : Nat)

def trapResult (project : Project) (position : Nat) (span : Surface0.Span) :
    Option SourceResult := do
  let file ← project.fileAt span.fileId
  return .overflow 134 position file.path.render.text span.line span.column

/-- Diagnostic positions are recovered from the source tree after a trap. -/
def sourceResult (input : Project × Surface0.Program) : State → Option SourceResult
  | .done (.ok n) => some (.returned (UInt8.ofNat n.toNat))
  | .done (.error (.trap .arithmeticOverflow span)) =>
    match evalBodyWith Prod.mk [] 0 input.2.body with
    | .error (position, _) => trapResult input.1 position span
    | .ok _ => none
  | _ => none

end ConcreteSpec.Slice0Source

#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.sourceResult.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.trapResult.eq_1
