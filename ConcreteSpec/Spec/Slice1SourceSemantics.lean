import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Surface0
import ConcreteSpec.Surface1

/-! Slice 1 source execution (STMT-4, STMT-7, ARITH-3 and Q9.1).
Execution starts from the written AST and uses written local names. Static admission
is separate: in particular, a program that reaches an overflow here can be refused
before execution by the arithmetic evidence rule. -/

namespace ConcreteSpec.Slice1Source
open Surface0 (Span)
open Surface1 (SourceProgram Statement u8)
open Core (AList)

/-- Slice 1 has only byte values and empty nominal struct values. -/
inductive Value where
  | byte (value : Int)
  | emptyStruct (name : String)
  deriving DecidableEq, Repr

def Value.ty : Value → Ty
  | .byte _ => u8
  | .emptyStruct name => .struct ⟨name⟩

/-- A moved slot retains its name so that a second use is distinguished from
a reference to a name that was never bound. -/
abbrev Env := AList String (Option Value)

inductive Fault where
  | trap (kind : Trap) (operator : Span)
  | stuck (reason : Stuck)
  deriving DecidableEq, Repr

/-- The result of a source run: a source terminal, whose sites are written spans (the trapping
operator, or the abort call), or a stuck state. -/
inductive Result where
  | done (outcome : Transition.SourceOutcome Span)
  | stuck (reason : Stuck)
  deriving DecidableEq, Repr

/-- A fault ends the run: a defined trap of its kind at its written operator, or a stuck state. -/
def Fault.result : Fault → Result
  | .trap kind operator => .done (.trapped kind.kind operator)
  | .stuck reason => .stuck reason

/-- Read a local by its written name: a byte is copied, an empty struct is moved out, and a moved
slot, an unbound name or the wrong mode is stuck. -/
def read (env : Env) (name : String) (move : Bool) : Except Fault (Value × Env) :=
  match AList.lookup env name with
  | none => .error (.stuck .unbound)
  | some none => .error (.stuck .movedRead)
  | some (some (.byte n)) =>
    if move then .error (.stuck .wrongMode) else .ok (.byte n, env)
  | some (some (.emptyStruct tag)) =>
    if move then .ok (.emptyStruct tag, AList.update env name (fun _ => none))
    else .error (.stuck .wrongMode)

/-- Checked `u8` addition: a byte, or a trap at the written operator. -/
def add (site : Span) (lhs rhs : Int) : Except Fault Value :=
  match checkedAdd .u8 lhs rhs with
  | .ok (.scalar (.int .u8 n)) => .ok (.byte n)
  | .trap kind => .error (.trap kind site)
  | _ => .error (.stuck .typeError)

/-- Thread the environment through each operand in source order. The first
failed operand determines the result, before the enclosing addition is attempted. -/
def evalExpr (decls : List String) (env : Env) :
    Surface1.Expr → Except Fault (Value × Env)
  | .integer n suffix _ =>
    if suffix.isNone then .ok (.byte n, env) else .error (.stuck .typeError)
  | .local name _ => read env name false
  | .move name _ _ => read env name true
  | .construct name _ _ =>
    if decls.contains name then .ok (.emptyStruct name, env)
    else .error (.stuck .typeError)
  | .add lhs rhs site => do
    let (.byte a, next) ← evalExpr decls env lhs | throw (.stuck .typeError)
    let (.byte b, final) ← evalExpr decls next rhs | throw (.stuck .typeError)
    return (← add site a b, final)

/-- Destructuring consumes its supplied value. An empty pattern introduces no
bindings, and keeps all changes made while evaluating the scrutinee. -/
def execBind (decls : List String) (env : Env) (name : String)
    (tail : Surface1.LetTail) (rhs : Surface1.Expr) : Except Fault Env := do
  let (value, next) ← evalExpr decls env rhs
  match tail with
  | .destructure _ =>
    if value.ty = .struct ⟨name⟩ then return next else throw (.stuck .typeError)
  | .typed ty _ =>
    unless value.ty = ty do throw (.stuck .typeError)
    return if name = "_" then next else (name, some value) :: next

/-- A final return evaluates its operand; its exit code is the value, which must lie in `0..255`.
A final abort traps at the written call span and performs no further evaluation. -/
def evalBody (decls : List String) (env : Env) : List Statement → Result
  | .bind name tail rhs _ _ _ :: rest =>
    match execBind decls env name tail rhs with
    | .ok next => evalBody decls next rest
    | .error fault => fault.result
  | [.ret rhs _ _] =>
    match evalExpr decls env rhs with
    | .ok (.byte value, _) =>
      if h : 0 ≤ value ∧ value < 256 then .done (.returned ⟨value.toNat, by omega⟩)
      else .stuck .typeError
    | .ok _ => .stuck .typeError
    | .error fault => fault.result
  | [.call name span _] =>
    if name = "abort" then .done (.trapped .abort span) else .stuck .typeError
  | _ => .stuck .typeError

def run (src : SourceProgram) : Result := evalBody src.declNames [] src.body

end ConcreteSpec.Slice1Source

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.Value.ty.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.read.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.add.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.add._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.add._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.add._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.add._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.evalExpr.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.evalExpr.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.evalExpr._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.execBind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.evalBody.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.evalBody.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.evalBody._sparseCasesOn_5.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice1Source.evalBody._sparseCasesOn_6.else_eq
