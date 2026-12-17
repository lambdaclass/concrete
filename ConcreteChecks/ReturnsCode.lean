import ConcreteSpec.Spec.Slice1Semantics

/-!
# The exit-status predicate of the source-row checks

Shared by the emitter (`scripts/checks/compiler/slice0_bir.lean`) and the row coverage measure
(`scripts/checks/compiler/row_coverage.lean`), which are scripts and cannot import each other.
-/

namespace ConcreteChecks

/-- Whether a Core outcome is an ordinary return with exit code `n`. -/
def returnsCode (o : ConcreteSpec.Outcome) (n : Nat) : Bool :=
  match o with
  | .done (.returned code) => code.val == n
  | _ => false

end ConcreteChecks
