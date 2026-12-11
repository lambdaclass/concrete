import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Surface0

/-! Slice 0 source execution (STMT-4, STMT-7, ARITH-3). Static admission is
a separate judgment. In particular, interpreting an addition here does not admit it. -/

namespace ConcreteSpec.Slice0Source
open Surface0 (Span Statement)

abbrev Env := List (String × Int)

inductive Fault where
  | trap (kind : Trap) (operator : Span)
  | stuck (reason : Stuck)
  deriving DecidableEq

/-- Use the checked Core arithmetic rule at the source operator's location. -/
def add (operator : Span) (a b : Int) : Except Fault Int :=
  match checkedAdd .u8 a b with
  | .ok (.scalar (.int .u8 value)) => .ok value
  | .trap kind => .error (.trap kind operator)
  | _ => .error (.stuck .typeError)

/-- Evaluate operands in source order, propagating the first failure. -/
def evalExpr (env : Env) : Surface0.Expr → Except Fault Int
  | .integer value _ _ => .ok value
  | .local name _ =>
    match env.lookup name with
    | some value => .ok value
    | none => .error (.stuck .unbound)
  | .add lhs rhs operator => do
    let a ← evalExpr env lhs
    let b ← evalExpr env rhs
    add operator a b

/-- Only a successful RHS extends the environment. A return ends execution. -/
def evalBody (env : Env) : List Statement → Except Fault Int
  | [] => .error (.stuck .typeError)
  | .bind binding _ :: rest => do
    let value ← evalExpr env binding.rhs
    evalBody ((binding.name, value) :: env) rest
  | .ret expr _ :: _ => evalExpr env expr

def run (ast : Surface0.Program) : Except Fault Int := evalBody [] ast.body

/-- The Core outcome of a slot-reporting source result: an exit code in `0..255`, or a defined
trap at the Core site of the reported slot. A value outside the exit range is stuck. -/
def outcome : Except (Nat × Fault) Int → Outcome
  | .ok value =>
    if h : 0 ≤ value ∧ value < 256 then .done (.returned ⟨value.toNat, by omega⟩) else .stuck .typeError
  | .error (slot, .trap kind _) => .done (.trapped kind.kind ⟨slot⟩)
  | .error (_, .stuck reason) => .stuck reason

end ConcreteSpec.Slice0Source

-- Own the equation lemmas used by the source-to-Core simulation.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.evalExpr.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.evalBody.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.add.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.add._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.add._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.add._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.add._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.run.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.outcome.eq_1
