import ConcreteSpec.Spec.Slice0SourceSemantics

namespace ConcreteSpec.Slice0Source

open Surface0 (Span Statement)

def compound : Surface0.Expr → Bool
  | .add .. => true
  | _ => false

/-- Counts diagnostic slots occupied by an expression used as an operand.
An atomic left operand takes a slot when its sibling is compound. -/
def operandSlots : Surface0.Expr → Nat
  | .integer .. | .local .. => 0
  | .add left right _ =>
    operandSlots left + (if !compound left && compound right then 1 else 0) +
      operandSlots right + 1

def leftSlots (left right : Surface0.Expr) : Nat :=
  operandSlots left + (if !compound left && compound right then 1 else 0)

def bindingSlots (rhs : Surface0.Expr) : Nat :=
  if compound rhs then operandSlots rhs else 1

/-- Report a failing addition at its structural diagnostic position. Slot
allocation includes source bindings and the left operands reserved before a
compound right operand. The evaluation rules themselves only use spans. -/
def evalExprWith {F : Type} (report : Nat → Fault → F) (env : Env) (position : Nat) :
    Surface0.Expr → Except F Int
  | .integer value _ _ => .ok value
  | .local name _ =>
    match env.lookup name with
    | some value => .ok value
    | none => .error (report 0 (.stuck .unbound))
  | .add left right operator => do
    let a ← evalExprWith report env position left
    let rightStart := position + leftSlots left right
    let b ← evalExprWith report env rightStart right
    (add operator a b).mapError (report (rightStart + operandSlots right))

def evalBodyWith {F : Type} (report : Nat → Fault → F) (env : Env) (position : Nat) :
    List Statement → Except F Int
  | [] => .error (report 0 (.stuck .typeError))
  | .bind binding _ :: rest => do
    let value ← evalExprWith report env position binding.rhs
    evalBodyWith report ((binding.name, value) :: env) (position + bindingSlots binding.rhs) rest
  | .ret expr _ :: _ => evalExprWith report env position expr

theorem expr_erases (env : Env) (position : Nat) (expr : Surface0.Expr) :
    evalExprWith (fun _ fault => fault) env position expr = evalExpr env expr := by
  induction expr generalizing position with
  | integer => rfl
  | «local» name => cases h : env.lookup name <;> simp [evalExprWith, evalExpr, h]
  | add left right operator ihLeft ihRight =>
    simp only [evalExprWith, evalExpr, ihLeft, ihRight]
    cases evalExpr env left <;> simp only [Bind.bind, Except.bind]
    rename_i a
    cases evalExpr env right <;> try rfl
    rename_i b
    change (add operator a b).mapError id = add operator a b
    cases add operator a b <;> rfl

theorem body_erases (env : Env) (position : Nat) (body : List Statement) :
    evalBodyWith (fun _ fault => fault) env position body = evalBody env body := by
  induction body generalizing env position with
  | nil => rfl
  | cons statement rest ih =>
    cases statement with
    | ret => exact expr_erases ..
    | bind binding =>
      simp only [evalBodyWith, evalBody, expr_erases, Bind.bind, Except.bind]
      cases evalExpr env binding.rhs with
      | error => rfl
      | ok => apply ih

private theorem mapError_bind {α β F G : Type} (result : Except F α)
    (f : α → Except F β) (erase : F → G) :
    (result >>= f).mapError erase =
      (result.mapError erase >>= fun a => (f a).mapError erase) := by
  cases result <;> rfl

private theorem expr_report_fault (env : Env) (position : Nat) (expr : Surface0.Expr) :
    (evalExprWith Prod.mk env position expr).mapError Prod.snd = evalExpr env expr := by
  induction expr generalizing position with
  | integer => rfl
  | «local» name =>
    simp only [evalExprWith, evalExpr]
    cases env.lookup name <;> rfl
  | add left right site ihLeft ihRight =>
    simp only [evalExprWith, evalExpr, mapError_bind, ihLeft, ihRight]
    congr
    funext a
    congr
    funext b
    cases add site a b <;> rfl

theorem body_report_fault (env : Env) (position : Nat) (body : List Statement) :
    (evalBodyWith Prod.mk env position body).mapError Prod.snd = evalBody env body := by
  induction body generalizing env position with
  | nil => rfl
  | cons stmt rest ih =>
    cases stmt with
    | ret => exact expr_report_fault ..
    | bind =>
      simp only [evalBodyWith, evalBody, mapError_bind, expr_report_fault, ih]

end ConcreteSpec.Slice0Source

-- Realize the equations used by the preparation simulation in their defining module.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.leftSlots.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.operandSlots.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.operandSlots.eq_2
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.operandSlots.eq_3
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.operandSlots.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.compound.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.compound.eq_2
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.compound._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.bindingSlots.eq_1
