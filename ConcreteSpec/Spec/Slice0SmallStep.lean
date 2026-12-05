import ConcreteSpec.Spec.Slice0SourceSemantics

namespace ConcreteSpec.Slice0Source

open Surface0 (Span Statement)

/-- The continuation of an expression evaluation. The binding continuation
retains the statements that become executable after its RHS succeeds. -/
inductive Context where
  | returning
  | binding (name : String) (rest : List Statement)
  | left (right : Surface0.Expr) (operator : Span) (outer : Context)
  | right (left : Int) (operator : Span) (outer : Context)

inductive State where
  | body (env : Env) (statements : List Statement)
  | expression (env : Env) (expr : Surface0.Expr) (context : Context)
  | value (env : Env) (value : Int) (context : Context)
  | done (result : Except Fault Int)

/-- One transition of source execution, before hosted observation. -/
def next : State → Option State
  | .body _ [] => some (.done (.error (.stuck .typeError)))
  | .body env (.bind binding _ :: rest) =>
    some (.expression env binding.rhs (.binding binding.name rest))
  | .body env (.ret expr _ :: _) => some (.expression env expr .returning)
  | .expression env (.integer n _ _) k => some (.value env n k)
  | .expression env (.local name _) k =>
    match env.lookup name with
    | none => some (.done (.error (.stuck .unbound)))
    | some n => some (.value env n k)
  | .expression env (.add left right operator) k =>
    some (.expression env left (.left right operator k))
  | .value _ n .returning => some (.done (.ok n))
  | .value env n (.binding name rest) => some (.body ((name, n) :: env) rest)
  | .value env n (.left right operator k) =>
    some (.expression env right (.right n operator k))
  | .value env n (.right left operator k) =>
    match add operator left n with
    | .ok value => some (.value env value k)
    | .error fault => some (.done (.error fault))
  | .done _ => none

def Step (s t : State) : Prop := next s = some t

def start (ast : Surface0.Program) : State := .body [] ast.body

/-- A finite source execution, including the empty path. -/
inductive Path : State → State → Prop where
  | nil (s : State) : Path s s
  | cons {s t u : State} : Step s t → Path t u → Path s u

private theorem Path.append {a b c : State} (left : Path a b)
    (right : Path b c) : Path a c := by
  induction left with
  | nil => exact right
  | cons tick _ ih => exact .cons tick (ih right)

private theorem expression_steps (env : Env) (expr : Surface0.Expr) (k : Context) :
    Path (.expression env expr k)
      (match evalExpr env expr with
        | .ok n => .value env n k
        | .error fault => .done (.error fault)) := by
  induction expr generalizing k with
  | integer => exact .cons (by unfold Step; rfl) (.nil _)
  | «local» name =>
    cases h : env.lookup name <;>
      simp only [evalExpr, h] <;>
      exact .cons (by simp [Step, next, h]) (.nil _)
  | add left right operator ihLeft ihRight =>
    refine .cons (by unfold Step; rfl) ?_
    have lhs := ihLeft (.left right operator k)
    simp only [evalExpr, Bind.bind, Except.bind]
    cases hLeft : evalExpr env left with
    | error fault => simpa [hLeft] using lhs
    | ok a =>
      rw [hLeft] at lhs
      refine Path.append lhs (.cons (by unfold Step; rfl) ?_)
      have rhs := ihRight (.right a operator k)
      cases hRight : evalExpr env right with
      | error fault => simpa [hRight] using rhs
      | ok b =>
        rw [hRight] at rhs
        refine Path.append rhs ?_
        cases hAdd : add operator a b <;>
          exact .cons (by simp [Step, next, hAdd]) (.nil _)

private theorem body_steps (env : Env) (body : List Statement) :
    Path (.body env body) (.done (evalBody env body)) := by
  induction body generalizing env with
  | nil => exact .cons (by unfold Step; rfl) (.nil _)
  | cons statement rest ih =>
    cases statement with
    | bind binding span =>
      refine .cons (by unfold Step; rfl) ?_
      have rhs := expression_steps env binding.rhs (.binding binding.name rest)
      simp only [evalBody, Bind.bind, Except.bind]
      cases h : evalExpr env binding.rhs with
      | error fault => simpa [h] using rhs
      | ok value =>
        rw [h] at rhs
        exact Path.append rhs (.cons (by unfold Step; rfl) (ih _))
    | ret expr span =>
      refine .cons (by unfold Step; rfl) ?_
      have rhs := expression_steps env expr .returning
      simp only [evalBody]
      cases h : evalExpr env expr with
      | error fault => simpa [h] using rhs
      | ok value =>
        rw [h] at rhs
        exact Path.append rhs (.cons (by unfold Step; rfl) (.nil _))

theorem run_reachable (ast : Surface0.Program) :
    Path (start ast) (.done (run ast)) :=
  body_steps [] ast.body

private theorem done_unique {s : State} {a b : Except Fault Int}
    (path : Path s (.done a)) (other : Path s (.done b)) : a = b := by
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
    | cons first rest =>
      exact ih (Option.some.inj (tick.symm.trans first) ▸ rest) he

theorem run_adequate (ast : Surface0.Program) (result : Except Fault Int) :
    Path (start ast) (.done result) ↔ run ast = result :=
  ⟨done_unique (run_reachable ast), fun h => h ▸ run_reachable ast⟩

end ConcreteSpec.Slice0Source

#guard_msgs (drop info) in #print axioms ConcreteSpec.Slice0Source.next.eq_1
