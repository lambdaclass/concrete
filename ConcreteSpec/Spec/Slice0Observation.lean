import ConcreteSpec.Spec.Slice0SmallStep
import ConcreteSpec.Spec.Transition

/-! # Slice 0 source observation

A terminal source state denotes a `SourceOutcome` over located sites: an exit code in `0..255`,
or an overflow trap at the slot and operator span the transition stamped. A value outside the
exit range, and every stuck terminal, has no outcome. The hosted observation is the shared
`projectObservation` of that outcome; the site is resolved in the source project. No observation
replays the program. -/

namespace ConcreteSpec.Slice0Source

open Core.SourcePathSpan (Project)
open ConcreteSpec.Transition

/-- A located source site: the diagnostic slot of the operation and the operator's span. -/
structure Site where
  slot : Nat
  span : Surface0.Span
  deriving DecidableEq, Repr

/-- The successful terminal of a source state, before observation. -/
def terminal : State → Option (SourceOutcome Site)
  | .done (.ok n) => if h : 0 ≤ n ∧ n < 256 then some (.returned ⟨n.toNat, by omega⟩) else none
  | .done (.error (slot, .trap .arithmeticOverflow span)) => some (.trapped .overflow ⟨slot, span⟩)
  | _ => none

/-- Resolve a located site to the runtime diagnostic site: the slot, and the operator's file
path, line and column in the project. -/
def resolveSite (project : Project) (site : Site) : Option DiagnosticSite := do
  let file ← project.fileAt site.span.fileId
  return ⟨⟨site.slot⟩, ⟨file.path.render.text, site.span.line, site.span.column⟩⟩

/-- The hosted observation of a source state. -/
def observe (input : Project × Surface0.Program) (s : State) : Option Observation :=
  (terminal s).bind (projectObservation (resolveSite input.1))

/-- Only terminals are observed. -/
theorem observe_of_step {input : Project × Surface0.Program} {s t : State} (tick : Step s t) :
    observe input s = none := by
  cases s with
  | done => cases tick
  | body | expression | value => rfl

theorem terminal_ok {n : Int} (bounds : 0 ≤ n ∧ n < 256) :
    terminal (.done (.ok n)) = some (.returned ⟨n.toNat, by omega⟩) := by
  simp [terminal, bounds]

theorem terminal_ok_none {n : Int} (outside : ¬ (0 ≤ n ∧ n < 256)) : terminal (.done (.ok n)) = none := by
  simp [terminal, outside]

/-- Raw values outside the exit range have no observation; the bounds are observed. -/
example (input : Project × Surface0.Program) :
    observe input (.done (.ok (-1))) = none ∧ observe input (.done (.ok 256)) = none ∧
    observe input (.done (.ok 0)) = some (.returned 0 ByteArray.empty) ∧
    observe input (.done (.ok 255)) = some (.returned 255 ByteArray.empty) := by
  refine ⟨?_, ?_, ?_, ?_⟩ <;> rfl

/-- A stuck terminal has no observation. -/
example (input : Project × Surface0.Program) (slot : Nat) :
    observe input (.done (.error (slot, .stuck .unbound))) = none := rfl

/-! ### Stamped trap sites

The column of each operator span marks which addition trapped; the slot is the structural one. -/

private def opAt (column : Nat) : Surface0.Span := ⟨column, column + 1, 1, column, ⟨0⟩⟩
private def lit (n : Nat) : Surface0.Expr := .integer n none (opAt 0)
private def returning (body : List Surface0.Statement) : Surface0.Program :=
  ⟨"main", opAt 0, body, opAt 0⟩
private def ret (e : Surface0.Expr) : Surface0.Statement := .ret e (opAt 0)

/-- The first operand traps: `(200 + 100) + 1` stops at the inner addition's slot 0. -/
example : terminal (.done (eval (returning [ret (.add (.add (lit 200) (lit 100) (opAt 5)) (lit 1) (opAt 9))]))) =
    some (.trapped .overflow ⟨0, opAt 5⟩) := by decide

/-- The second operand traps: in `1 + (200 + 100)` the atomic left operand reserves slot 0, so the
inner addition is slot 1. -/
example : terminal (.done (eval (returning [ret (.add (lit 1) (.add (lit 200) (lit 100) (opAt 9)) (opAt 3))]))) =
    some (.trapped .overflow ⟨1, opAt 9⟩) := by decide

/-- Nested: both operands succeed and the outer addition of `(1 + 2) + (200 + 55)` traps at
slot 2, after its two operands. -/
example : terminal (.done (eval (returning
      [ret (.add (.add (lit 1) (lit 2) (opAt 3)) (.add (lit 200) (lit 55) (opAt 12)) (opAt 7))]))) =
    some (.trapped .overflow ⟨2, opAt 7⟩) := by decide

/-- A shifted site: a preceding binding takes slot 0, so `255 + 1` traps at slot 1. -/
example : terminal (.done (eval (returning
      [.bind ⟨"x", opAt 0, lit 1⟩ (opAt 0), ret (.add (lit 255) (lit 1) (opAt 4))]))) =
    some (.trapped .overflow ⟨1, opAt 4⟩) := by decide

end ConcreteSpec.Slice0Source

#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.terminal.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.terminal.eq_2
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.terminal.eq_3
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.resolveSite.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.observe.eq_1
