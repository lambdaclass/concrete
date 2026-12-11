import ConcreteSpec.Spec.Slice0Diagnostics
import ConcreteSpec.Spec.Transition

/-! # Slice 0 source execution as transitions

Source execution is a transition system over the shared `Steps` (`ConcreteSpec.Transition`).
Each state carries the diagnostic slot of the written syntax it evaluates, numbered by the
structural convention of `Slice0Diagnostics` (`operandSlots`, `leftSlots`, `bindingSlots`):
statements take slots in written order, an addition takes the slot after its operands, and an
atomic left operand reserves a slot before a compound right operand. An addition carries its
own slot in its continuation, so a failing addition stops at its slot (`done`) without replaying
the program. `eval_adequate` relates the terminal reached from `start` to the slot-reporting
evaluator `evalBodyWith`; the transition relation is a function, so the terminal is unique. -/

namespace ConcreteSpec.Slice0Source

open Surface0 (Span Statement)
open ConcreteSpec.Transition (Steps)

/-- The continuation of an expression evaluation. A binding continuation retains the slot and
the statements that follow its RHS; an addition retains the slot its right operand starts at,
then its own slot. -/
inductive Context where
  | returning
  | binding (name : String) (next : Nat) (rest : List Statement)
  | left (right : Surface0.Expr) (operator : Span) (rightStart : Nat) (outer : Context)
  | right (left : Int) (operator : Span) (site : Nat) (outer : Context)

inductive State where
  | body (env : Env) (position : Nat) (statements : List Statement)
  | expression (env : Env) (position : Nat) (expr : Surface0.Expr) (context : Context)
  | value (env : Env) (value : Int) (context : Context)
  | done (result : Except (Nat × Fault) Int)

/-- One transition of source execution, before hosted observation. -/
def next : State → Option State
  | .body _ _ [] => some (.done (.error (0, .stuck .typeError)))
  | .body env position (.bind binding _ :: rest) =>
    some (.expression env position binding.rhs
      (.binding binding.name (position + bindingSlots binding.rhs) rest))
  | .body env position (.ret expr _ :: _) => some (.expression env position expr .returning)
  | .expression env _ (.integer n _ _) k => some (.value env n k)
  | .expression env _ (.local name _) k =>
    match env.lookup name with
    | none => some (.done (.error (0, .stuck .unbound)))
    | some n => some (.value env n k)
  | .expression env position (.add left right operator) k =>
    some (.expression env position left (.left right operator (position + leftSlots left right) k))
  | .value _ n .returning => some (.done (.ok n))
  | .value env n (.binding name position rest) => some (.body ((name, n) :: env) position rest)
  | .value env n (.left right operator rightStart k) =>
    some (.expression env rightStart right (.right n operator (rightStart + operandSlots right) k))
  | .value env n (.right left operator site k) =>
    match add operator left n with
    | .ok value => some (.value env value k)
    | .error fault => some (.done (.error (site, fault)))
  | .done _ => none

def Step (s t : State) : Prop := next s = some t

def start (ast : Surface0.Program) : State := .body [] 0 ast.body

/-- The terminal of the whole program: its value, or its first failure with the slot of the
operation that raised it. -/
def eval (ast : Surface0.Program) : Except (Nat × Fault) Int := evalBodyWith Prod.mk [] 0 ast.body

/-- The transition relation is a function. -/
theorem step_deterministic {s t u : State} (left : Step s t) (right : Step s u) : t = u :=
  Option.some.inj (left.symm.trans right)

/-- A terminal has no successor. -/
theorem done_final {result : Except (Nat × Fault) Int} {t : State} : ¬ Step (.done result) t :=
  nofun

private theorem expression_steps (env : Env) (position : Nat) (expr : Surface0.Expr) (k : Context) :
    Steps Step (.expression env position expr k)
      (match evalExprWith Prod.mk env position expr with
        | .ok n => .value env n k
        | .error fault => .done (.error fault)) := by
  induction expr generalizing position k with
  | integer => exact .single rfl
  | «local» name =>
    cases h : env.lookup name <;>
      simp only [evalExprWith, h] <;>
      exact .single (by simp [Step, next, h])
  | add left right operator ihLeft ihRight =>
    refine .cons rfl ?_
    have lhs := ihLeft position (.left right operator (position + leftSlots left right) k)
    simp only [evalExprWith, Bind.bind, Except.bind]
    cases hLeft : evalExprWith Prod.mk env position left with
    | error fault => simpa [hLeft] using lhs
    | ok a =>
      rw [hLeft] at lhs
      refine lhs.append (.cons rfl ?_)
      have rhs := ihRight (position + leftSlots left right)
        (.right a operator (position + leftSlots left right + operandSlots right) k)
      cases hRight : evalExprWith Prod.mk env (position + leftSlots left right) right with
      | error fault => simpa [hRight] using rhs
      | ok b =>
        rw [hRight] at rhs
        refine rhs.append ?_
        cases hAdd : add operator a b <;>
          exact .single (by simp [Step, next, hAdd, Except.mapError])

private theorem body_steps (env : Env) (position : Nat) (body : List Statement) :
    Steps Step (.body env position body) (.done (evalBodyWith Prod.mk env position body)) := by
  induction body generalizing env position with
  | nil => exact .single rfl
  | cons statement rest ih =>
    cases statement with
    | bind binding span =>
      refine .cons rfl ?_
      have rhs := expression_steps env position binding.rhs
        (.binding binding.name (position + bindingSlots binding.rhs) rest)
      simp only [evalBodyWith, Bind.bind, Except.bind]
      cases h : evalExprWith Prod.mk env position binding.rhs with
      | error fault => simpa [h] using rhs
      | ok value =>
        rw [h] at rhs
        exact rhs.append (.cons rfl (ih _ _))
    | ret expr span =>
      refine .cons rfl ?_
      have rhs := expression_steps env position expr .returning
      simp only [evalBodyWith]
      cases h : evalExprWith Prod.mk env position expr with
      | error fault => simpa [h] using rhs
      | ok value =>
        rw [h] at rhs
        exact rhs.append (.single rfl)

theorem eval_reachable (ast : Surface0.Program) : Steps Step (start ast) (.done (eval ast)) :=
  body_steps [] 0 ast.body

/-- Two paths from one state to terminals reach the same terminal. -/
theorem done_unique {s : State} {a b : Except (Nat × Fault) Int}
    (path : Steps Step s (.done a)) (other : Steps Step s (.done b)) : a = b := by
  generalize he : State.done a = endState at path
  induction path with
  | nil =>
    subst_vars
    cases other with
    | nil => rfl
    | cons tick _ => cases tick
  | cons tick _ ih =>
    cases other with
    | nil => cases tick
    | cons first rest => exact ih (step_deterministic tick first ▸ rest) he

/-- Source execution reaches exactly the terminal of the slot-reporting evaluator. -/
theorem eval_adequate (ast : Surface0.Program) (result : Except (Nat × Fault) Int) :
    Steps Step (start ast) (.done result) ↔ eval ast = result :=
  ⟨done_unique (eval_reachable ast), fun h => h ▸ eval_reachable ast⟩

/-- Forgetting slots gives the source evaluator `run`. -/
theorem eval_erases (ast : Surface0.Program) : (eval ast).mapError Prod.snd = run ast :=
  body_report_fault [] 0 ast.body

/-- A successful checked addition computes the sum. -/
theorem add_ok {operator : Span} {a b n : Int} (h : add operator a b = .ok n) : n = a + b := by
  by_cases range : IntTy.u8.inRange (a + b)
  · simp [add, checkedAdd, range] at h
    exact h.symm
  · simp [add, checkedAdd, range] at h

private theorem lookup_mem {env : Env} {name : String} {value : Int}
    (found : env.lookup name = some value) : ∃ entry ∈ env, entry.2 = value := by
  obtain ⟨front, back, split, _⟩ := List.lookup_eq_some_iff.mp found
  exact ⟨(name, value), split ▸ List.mem_append_right _ List.mem_cons_self, rfl⟩

/-- Literals are natural numbers and an addition sums its operands, so every value an expression
computes in a nonnegative environment is nonnegative. -/
private theorem expr_nonneg {env : Env} (envNonneg : ∀ entry ∈ env, 0 ≤ entry.2) {position : Nat}
    {expr : Surface0.Expr} {n : Int} (h : evalExprWith Prod.mk env position expr = .ok n) : 0 ≤ n := by
  induction expr generalizing position n with
  | integer value =>
    cases h
    exact Int.natCast_nonneg _
  | «local» name =>
    simp only [evalExprWith] at h
    cases found : env.lookup name with
    | none => rw [found] at h; cases h
    | some value =>
      rw [found] at h
      cases h
      obtain ⟨entry, member, rfl⟩ := lookup_mem found
      exact envNonneg entry member
  | add left right operator ihLeft ihRight =>
    simp only [evalExprWith, Bind.bind, Except.bind] at h
    cases hl : evalExprWith Prod.mk env position left with
    | error => rw [hl] at h; cases h
    | ok a =>
      rw [hl] at h
      cases hr : evalExprWith Prod.mk env (position + leftSlots left right) right with
      | error => rw [hr] at h; cases h
      | ok b =>
        rw [hr] at h
        dsimp only at h
        cases added : add operator a b with
        | error => rw [added] at h; cases h
        | ok value =>
          rw [added] at h
          cases h
          rw [add_ok added]
          exact Int.add_nonneg (ihLeft hl) (ihRight hr)

private theorem body_nonneg {env : Env} (envNonneg : ∀ entry ∈ env, 0 ≤ entry.2) {position : Nat}
    {body : List Statement} {n : Int} (h : evalBodyWith Prod.mk env position body = .ok n) : 0 ≤ n := by
  induction body generalizing env position with
  | nil => cases h
  | cons statement rest ih =>
    cases statement with
    | ret expr => exact expr_nonneg envNonneg h
    | bind binding =>
      simp only [evalBodyWith, Bind.bind, Except.bind] at h
      cases hv : evalExprWith Prod.mk env position binding.rhs with
      | error => rw [hv] at h; cases h
      | ok value =>
        rw [hv] at h
        refine ih (fun entry member => ?_) h
        rcases List.mem_cons.mp member with rfl | member
        · exact expr_nonneg envNonneg hv
        · exact envNonneg entry member

/-- A program's value is nonnegative. -/
theorem eval_nonneg {ast : Surface0.Program} {n : Int} (h : eval ast = .ok n) : 0 ≤ n :=
  body_nonneg (fun _ member => by cases member) h

end ConcreteSpec.Slice0Source

#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.next.eq_1
