import Concrete.Frontend.Validate

/-!
# Surface-preparation refusals: soundness and completeness

Surface preparation (`SurfacePreparation.prepareSurface0`) checks the slice-0 surface rules of a
parsed program before Core checking, on both routes. `Violation program rule` is the
specification's verdict: the judgment of the registered rule `rule` fails on `program`, at the
entry name, at a binding or operand reached before any return, or on the whole body
(`Slice0Rules.ReachableBody`, `Slice0Rules.Returns`).

`FirstViolation program rule location` adds the
[refusal-precedence decision](../../docs/decisions.md#decided-2026-11-28-refusal-precedence)
within the stage: `rule` is the program's first violation in source order (`BodyFirst` lists the
order, including the fixed order of the three judgments on one binding name), and `location` is
where the program breaks it: the entry name, the binding's name, the operand, the statement after
the return, or the closing brace. It is a violation
(`FirstViolation.violation`), it exists whenever a violation does (`first_of_violation`), and it
is unique (`FirstViolation.unique`).

* `prepare_first`: every refusal of surface preparation reports the rule of the program's first
  violation, with that violation's location as its primary span; `prepare_sound` is its corollary for `Violation`.
* `prepare_complete`: every program that violates a surface rule is refused.
* `prepare_first_complete`: surface preparation reports exactly the program's first violation, at its
  location.
-/

namespace Concrete.Frontend.SurfaceRefusals

open ConcreteSpec.Core ConcreteSpec.StageInterface ConcreteSpec.StageInterface.SurfacePreparation
open ConcreteSpec.Surface0 (Program Statement Binding Expr checkBody checkLocatedBody)
open Concrete.Frontend.Validate

/-- `Reaches names stmts names' tail`: `tail` follows the leading bindings of `stmts`, entered
with the locals `names` in scope; `names'` adds those bindings' names, innermost first. -/
inductive Reaches : List String → List Statement → List String → List Statement → Prop
  | here {names : List String} {stmts : List Statement} : Reaches names stmts names stmts
  | bind {names names' : List String} {binding : Binding} {span : ConcreteSpec.Surface0.Span}
      {rest tail : List Statement} :
      Reaches (binding.name :: names) rest names' tail →
      Reaches names (.bind binding span :: rest) names' tail

/-- An operand violates a surface rule with the locals `names` in scope. -/
inductive ExprViolation (names : List String) : Expr → RuleId → Prop
  | suffix {value : Nat} {suffix : Option ConcreteSpec.IntTy} {span : ConcreteSpec.Surface0.Span} :
      ¬ Slice0Rules.ExpectedTypeLiteral suffix →
      ExprViolation names (.integer value suffix span) ⟨``Slice0Rules.ExpectedTypeLiteral, 1⟩
  | unbound {name : String} {span : ConcreteSpec.Surface0.Span} :
      ¬ Slice0Rules.LocalBound (name, names) →
      ExprViolation names (.local name span) ⟨``Slice0Rules.LocalBound, 1⟩
  | left {lhs rhs : Expr} {operator : ConcreteSpec.Surface0.Span} {rule : RuleId} :
      ExprViolation names lhs rule → ExprViolation names (.add lhs rhs operator) rule
  | right {lhs rhs : Expr} {operator : ConcreteSpec.Surface0.Span} {rule : RuleId} :
      ExprViolation names rhs rule → ExprViolation names (.add lhs rhs operator) rule

/-- The program violates the registered surface rule `rule`. -/
inductive Violation (program : Program) : RuleId → Prop
  | entry : ¬ Slice0Rules.EntryName program.name →
      Violation program ⟨``Slice0Rules.EntryName, 1⟩
  | wildcard {names : List String} {binding : Binding} {span : ConcreteSpec.Surface0.Span} {rest : List Statement} :
      Reaches [] program.body names (.bind binding span :: rest) →
      ¬ Slice0Rules.NamedBinding binding.name →
      Violation program ⟨``Slice0Rules.NamedBinding, 1⟩
  | duplicate {names : List String} {binding : Binding} {span : ConcreteSpec.Surface0.Span} {rest : List Statement} :
      Reaches [] program.body names (.bind binding span :: rest) →
      ¬ Slice0Rules.FreshLocal (binding.name, names) →
      Violation program ⟨``Slice0Rules.FreshLocal, 1⟩
  | reserved {names : List String} {binding : Binding} {span : ConcreteSpec.Surface0.Span} {rest : List Statement} :
      Reaches [] program.body names (.bind binding span :: rest) →
      ¬ Slice0Rules.UnreservedLocal binding.name →
      Violation program ⟨``Slice0Rules.UnreservedLocal, 2⟩
  | binding {names : List String} {binding : Binding} {span : ConcreteSpec.Surface0.Span} {rest : List Statement}
      {rule : RuleId} :
      Reaches [] program.body names (.bind binding span :: rest) →
      ExprViolation names binding.rhs rule → Violation program rule
  | result {names : List String} {value : Expr} {span : ConcreteSpec.Surface0.Span} {rest : List Statement}
      {rule : RuleId} :
      Reaches [] program.body names (.ret value span :: rest) →
      ExprViolation names value rule → Violation program rule
  | unreachable : ¬ Slice0Rules.ReachableBody program.body →
      Violation program ⟨``Slice0Rules.ReachableBody, 1⟩
  | fallthrough : ¬ Slice0Rules.Returns program.body →
      Violation program ⟨``Slice0Rules.Returns, 1⟩

/-- No operand of `e` violates a surface rule with the locals `names` in scope. -/
def ExprClean (names : List String) (e : Expr) : Prop := ∀ rule, ¬ ExprViolation names e rule

/-- `rule` is the first violation of the operand `e` in source order, at `location`, the operand
that breaks it: in a sum, the right operand is reached only when the left one has no violation. -/
inductive ExprFirst (names : List String) : Expr → RuleId → ConcreteSpec.Surface0.Span → Prop
  | suffix {value : Nat} {suffix : Option ConcreteSpec.IntTy} {span : ConcreteSpec.Surface0.Span} :
      ¬ Slice0Rules.ExpectedTypeLiteral suffix →
      ExprFirst names (.integer value suffix span) ⟨``Slice0Rules.ExpectedTypeLiteral, 1⟩ span
  | unbound {name : String} {span : ConcreteSpec.Surface0.Span} :
      ¬ Slice0Rules.LocalBound (name, names) →
      ExprFirst names (.local name span) ⟨``Slice0Rules.LocalBound, 1⟩ span
  | left {lhs rhs : Expr} {operator location : ConcreteSpec.Surface0.Span} {rule : RuleId} :
      ExprFirst names lhs rule location → ExprFirst names (.add lhs rhs operator) rule location
  | right {lhs rhs : Expr} {operator location : ConcreteSpec.Surface0.Span} {rule : RuleId} :
      ExprClean names lhs → ExprFirst names rhs rule location →
      ExprFirst names (.add lhs rhs operator) rule location

/-- `rule` is the first violation of the statements `stmts`, entered with the locals `names` in
scope, in source order: a binding's name before its right-hand side, a statement before the next,
a return's operand before a statement after it, and the missing return at the closing brace last.
The three judgments on a binding's name are taken in the order `NamedBinding`, `FreshLocal`,
`UnreservedLocal`. The last index is the violation's location: the binding's name, the operand
(`ExprFirst`), the statement after the return, or the closing brace `closeBrace`. -/
inductive BodyFirst (closeBrace : ConcreteSpec.Surface0.Span) :
    List String → List Statement → RuleId → ConcreteSpec.Surface0.Span → Prop
  | wildcard {names : List String} {binding : Binding} {span : ConcreteSpec.Surface0.Span}
      {rest : List Statement} :
      ¬ Slice0Rules.NamedBinding binding.name →
      BodyFirst closeBrace names (.bind binding span :: rest) ⟨``Slice0Rules.NamedBinding, 1⟩ binding.span
  | duplicate {names : List String} {binding : Binding} {span : ConcreteSpec.Surface0.Span}
      {rest : List Statement} :
      Slice0Rules.NamedBinding binding.name → ¬ Slice0Rules.FreshLocal (binding.name, names) →
      BodyFirst closeBrace names (.bind binding span :: rest) ⟨``Slice0Rules.FreshLocal, 1⟩ binding.span
  | reserved {names : List String} {binding : Binding} {span : ConcreteSpec.Surface0.Span}
      {rest : List Statement} :
      Slice0Rules.NamedBinding binding.name → Slice0Rules.FreshLocal (binding.name, names) →
      ¬ Slice0Rules.UnreservedLocal binding.name →
      BodyFirst closeBrace names (.bind binding span :: rest) ⟨``Slice0Rules.UnreservedLocal, 2⟩ binding.span
  | binding {names : List String} {binding : Binding} {span location : ConcreteSpec.Surface0.Span}
      {rest : List Statement} {rule : RuleId} :
      Slice0Rules.NamedBinding binding.name → Slice0Rules.FreshLocal (binding.name, names) →
      Slice0Rules.UnreservedLocal binding.name → ExprFirst names binding.rhs rule location →
      BodyFirst closeBrace names (.bind binding span :: rest) rule location
  | next {names : List String} {binding : Binding} {span location : ConcreteSpec.Surface0.Span}
      {rest : List Statement} {rule : RuleId} :
      Slice0Rules.NamedBinding binding.name → Slice0Rules.FreshLocal (binding.name, names) →
      Slice0Rules.UnreservedLocal binding.name → ExprClean names binding.rhs →
      BodyFirst closeBrace (binding.name :: names) rest rule location →
      BodyFirst closeBrace names (.bind binding span :: rest) rule location
  | result {names : List String} {value : Expr} {span location : ConcreteSpec.Surface0.Span}
      {rest : List Statement} {rule : RuleId} :
      ExprFirst names value rule location →
      BodyFirst closeBrace names (.ret value span :: rest) rule location
  | unreachable {names : List String} {value : Expr} {span : ConcreteSpec.Surface0.Span}
      {next : Statement} {rest : List Statement} :
      ExprClean names value →
      BodyFirst closeBrace names (.ret value span :: next :: rest) ⟨``Slice0Rules.ReachableBody, 1⟩ next.span
  | fallthrough {names : List String} :
      BodyFirst closeBrace names [] ⟨``Slice0Rules.Returns, 1⟩ closeBrace

/-- `rule` is the program's first surface violation in source order (the
[refusal-precedence decision](../../docs/decisions.md#decided-2026-11-28-refusal-precedence)),
at `location`: the entry name, then the body (`BodyFirst`). `FirstViolation.violation`: it is a
`Violation`; `first_of_violation`: a program with a violation has one; `FirstViolation.unique`:
the rule and the location are unique. -/
inductive FirstViolation (program : Program) : RuleId → ConcreteSpec.Surface0.Span → Prop
  | entry : ¬ Slice0Rules.EntryName program.name →
      FirstViolation program ⟨``Slice0Rules.EntryName, 1⟩ program.nameSpan
  | body {rule : RuleId} {location : ConcreteSpec.Surface0.Span} :
      Slice0Rules.EntryName program.name →
      BodyFirst program.closeBrace [] program.body rule location →
      FirstViolation program rule location

/-! ## Except lemmas -/

private theorem bind_eq_error {ε α β : Type _} {x : Except ε α} {f : α → Except ε β} {e : ε} :
    (x >>= f) = .error e ↔ x = .error e ∨ ∃ a, x = .ok a ∧ f a = .error e := by
  cases x <;> simp [bind, Except.bind]

private theorem bind_eq_ok {ε α β : Type _} {x : Except ε α} {f : α → Except ε β} {b : β} :
    (x >>= f) = .ok b ↔ ∃ a, x = .ok a ∧ f a = .ok b := by
  cases x <;> simp [bind, Except.bind]

private theorem error_bind {ε α β : Type _} {e : ε} {f : α → Except ε β} :
    (Except.error e >>= f) = .error e := rfl

private theorem ok_bind {ε α β : Type _} {a : α} {f : α → Except ε β} :
    (Except.ok a >>= f) = f a := rfl

private theorem pure_bind {ε α β : Type _} {a : α} {f : α → Except ε β} :
    (pure a >>= f : Except ε β) = f a := rfl

private theorem bind_error_of_left {ε α β : Type _} {x : Except ε α} {f : α → Except ε β}
    (h : ∃ e, x = .error e) : ∃ e, (x >>= f) = .error e := by
  obtain ⟨e, rfl⟩ := h
  exact ⟨e, rfl⟩

private theorem bind_error_of_right {ε α β : Type _} {x : Except ε α} {f : α → Except ε β}
    (h : ∀ a, ∃ e, f a = .error e) : ∃ e, (x >>= f) = .error e := by
  cases x with
  | error e => exact ⟨e, rfl⟩
  | ok a => exact h a

/-! ## The body checker of the specification -/

private theorem lookup_eq_none (scope : Scope) (name : String) :
    scope.lookup name = none ↔ name ∉ scope.map Prod.fst := by
  induction scope with
  | nil => simp [List.lookup]
  | cons entry rest ih =>
    obtain ⟨key, value⟩ := entry
    by_cases same : name = key
    · subst same; simp [List.lookup]
    · have differ : (name == key) = false := by simp [same]
      simp only [List.lookup, differ, ih, List.map_cons, List.mem_cons, same, false_or]

private theorem Reaches.step {names names' : List String} {stmts rest : List Statement}
    {binding : Binding} {span : ConcreteSpec.Surface0.Span}
    (reaches : Reaches names stmts names' (.bind binding span :: rest)) :
    Reaches names stmts (binding.name :: names') rest := by
  generalize same : Statement.bind binding span :: rest = tail at reaches
  induction reaches with
  | here => subst same; exact .bind .here
  | bind _ ih => exact .bind (ih same)

private theorem go_reaches {names names' : List String} {stmts tail : List Statement}
    (reaches : Reaches names stmts names' tail) (acc : List Binding) :
    ∃ acc', checkLocatedBody.go acc stmts = checkLocatedBody.go acc' tail := by
  induction reaches generalizing acc with
  | here => exact ⟨acc, rfl⟩
  | @bind _ _ binding span rest _ _ ih =>
    obtain ⟨acc', eq⟩ := ih (binding :: acc)
    exact ⟨acc', eq⟩

private theorem reaches_of_fallthrough (stmts : List Statement) (names : List String)
    (acc : List Binding) (fails : checkLocatedBody.go acc stmts = .error .fallthrough) :
    ∃ names', Reaches names stmts names' [] := by
  induction stmts generalizing names acc with
  | nil => exact ⟨names, .here⟩
  | cons stmt rest ih =>
    cases stmt with
    | bind binding span =>
      obtain ⟨names', reaches⟩ := ih (binding.name :: names) (binding :: acc) fails
      exact ⟨names', .bind reaches⟩
    | ret value span =>
      cases rest with
      | nil => cases fails
      | cons next rest => cases fails

private theorem reaches_of_unreachable (stmts : List Statement) (names : List String)
    (acc : List Binding) {span : ConcreteSpec.Surface0.Span}
    (fails : checkLocatedBody.go acc stmts = .error (.unreachable span)) :
    ∃ names' value span' next rest, Reaches names stmts names' (.ret value span' :: next :: rest) := by
  induction stmts generalizing names acc with
  | nil => cases fails
  | cons stmt rest ih =>
    cases stmt with
    | bind binding span =>
      obtain ⟨names', value, span', next, rest', reaches⟩ :=
        ih (binding.name :: names) (binding :: acc) fails
      exact ⟨names', value, span', next, rest', .bind reaches⟩
    | ret value span' =>
      cases rest with
      | nil => cases fails
      | cons next rest => exact ⟨names, value, span', next, rest, .here⟩

private theorem not_returns_iff (body : List Statement) :
    ¬ Slice0Rules.Returns body ↔ checkLocatedBody.go [] body = .error .fallthrough := by
  unfold Slice0Rules.Returns checkBody checkLocatedBody
  cases checkLocatedBody.go [] body with
  | ok => simp [Except.map]
  | error e => cases e <;> simp [Except.map]

private theorem not_reachable_iff (body : List Statement) :
    ¬ Slice0Rules.ReachableBody body ↔
      ∃ span, checkLocatedBody.go [] body = .error (.unreachable span) := by
  unfold Slice0Rules.ReachableBody checkBody checkLocatedBody
  cases checkLocatedBody.go [] body with
  | ok => simp [Except.map]
  | error e => cases e <;> simp [Except.map]

/-! ## One step of the body pass -/

private theorem bind_refused {scope : Scope} {s : State} {closeBrace : ConcreteSpec.Surface0.Span}
    {binding : Binding} {span : ConcreteSpec.Surface0.Span} {rest : List Statement}
    {cause : RefusalCause}
    (refused : mirrorBody scope s closeBrace (.bind binding span :: rest) = .error cause) :
    (¬ Slice0Rules.NamedBinding binding.name ∧ cause = .surface (.wildcard binding.span)) ∨
    (Slice0Rules.NamedBinding binding.name ∧ binding.name ∈ scope.map Prod.fst ∧
      cause = .surface (.duplicateBinder binding.name binding.span)) ∨
    (Slice0Rules.NamedBinding binding.name ∧ binding.name ∉ scope.map Prod.fst ∧
      ¬ Slice0Rules.UnreservedLocal binding.name ∧
      cause = .surface (.reservedBinder binding.name binding.span)) ∨
    (Slice0Rules.NamedBinding binding.name ∧ binding.name ∉ scope.map Prod.fst ∧
      Slice0Rules.UnreservedLocal binding.name ∧
      (mirrorExpr scope s binding.rhs = .error cause ∨
        ∃ out x s', mirrorExpr scope s binding.rhs = .ok out ∧
          mirrorBody ((binding.name, x) :: scope) s' closeBrace rest = .error cause)) := by
  unfold mirrorBody at refused
  by_cases named : Slice0Rules.NamedBinding binding.name
  · by_cases fresh : binding.name ∈ scope.map Prod.fst
    · simp only [named, fresh] at refused
      simp only [↓reduceIte, pure_bind, error_bind, Except.error.injEq] at refused
      exact .inr (.inl ⟨named, fresh, refused.symm⟩)
    · by_cases unreserved : Slice0Rules.UnreservedLocal binding.name
      · simp only [named, fresh, unreserved, ↓reduceIte,
          pure_bind, bind_eq_error] at refused
        rcases refused with expr | ⟨out, ok, after⟩
        · exact .inr (.inr (.inr ⟨named, fresh, unreserved, .inl expr⟩))
        · exact .inr (.inr (.inr ⟨named, fresh, unreserved, .inr ⟨out, _, _, ok, after⟩⟩))
      · simp only [named, fresh, unreserved, ↓reduceIte,
          pure_bind, error_bind, Except.error.injEq] at refused
        exact .inr (.inr (.inl ⟨named, fresh, unreserved, refused.symm⟩))
  · simp only [named, ↓reduceIte, error_bind, Except.error.injEq] at refused
    exact .inl ⟨named, refused.symm⟩

private theorem bind_ok {scope : Scope} {s : State} {closeBrace : ConcreteSpec.Surface0.Span}
    {binding : Binding} {span : ConcreteSpec.Surface0.Span} {rest : List Statement} {p : EarlyProgram}
    (ok : mirrorBody scope s closeBrace (.bind binding span :: rest) = .ok p) :
    Slice0Rules.NamedBinding binding.name ∧ binding.name ∉ scope.map Prod.fst ∧
    Slice0Rules.UnreservedLocal binding.name ∧ (∃ out, mirrorExpr scope s binding.rhs = .ok out) ∧
    ∃ x s', mirrorBody ((binding.name, x) :: scope) s' closeBrace rest = .ok p := by
  unfold mirrorBody at ok
  by_cases named : Slice0Rules.NamedBinding binding.name
  · by_cases fresh : binding.name ∈ scope.map Prod.fst
    · simp only [named, fresh, ↓reduceIte, pure_bind, error_bind] at ok
      cases ok
    · by_cases unreserved : Slice0Rules.UnreservedLocal binding.name
      · simp only [named, fresh, unreserved, ↓reduceIte,
          pure_bind, bind_eq_ok] at ok
        obtain ⟨out, expr, after⟩ := ok
        exact ⟨named, fresh, unreserved, ⟨out, expr⟩, _, _, after⟩
      · simp only [named, fresh, unreserved, ↓reduceIte,
          pure_bind, error_bind] at ok
        cases ok
  · simp only [named, ↓reduceIte, error_bind] at ok
    cases ok

private theorem ret_ok {scope : Scope} {s : State} {closeBrace : ConcreteSpec.Surface0.Span}
    {value : Expr} {span : ConcreteSpec.Surface0.Span} {rest : List Statement} {p : EarlyProgram}
    (ok : mirrorBody scope s closeBrace (.ret value span :: rest) = .ok p) :
    (∃ out, mirrorExpr scope s value = .ok out) ∧ rest = [] := by
  unfold mirrorBody at ok
  simp only [bind_eq_ok] at ok
  obtain ⟨out, expr, after⟩ := ok
  refine ⟨⟨out, expr⟩, ?_⟩
  cases rest with
  | nil => rfl
  | cons next rest => cases after

/-! ## The first violation is a violation, and is unique -/

theorem ExprFirst.violation {names : List String} {e : Expr} {rule : RuleId}
    {location : ConcreteSpec.Surface0.Span} (first : ExprFirst names e rule location) : ExprViolation names e rule := by
  induction first with
  | suffix untyped => exact .suffix untyped
  | unbound unbound => exact .unbound unbound
  | left _ ih => exact .left ih
  | right _ _ ih => exact .right ih

private theorem ExprFirst.clash {names : List String} {e : Expr} {rule : RuleId}
    {location : ConcreteSpec.Surface0.Span} (clean : ExprClean names e)
    (first : ExprFirst names e rule location) : False :=
  clean rule first.violation

theorem ExprFirst.unique {names : List String} {e : Expr} {rule rule' : RuleId}
    {location location' : ConcreteSpec.Surface0.Span} (first : ExprFirst names e rule location)
    (first' : ExprFirst names e rule' location') : rule = rule' ∧ location = location' := by
  induction first with
  | suffix _ => cases first'; exact ⟨rfl, rfl⟩
  | unbound _ => cases first'; exact ⟨rfl, rfl⟩
  | left _ ih =>
    cases first' with
    | left left' => exact ih left'
    | right clean _ => exact (ExprFirst.clash clean ‹_›).elim
  | right clean _ ih =>
    cases first' with
    | left left' => exact (ExprFirst.clash clean left').elim
    | right _ right' => exact ih right'

/-- A first violation of statements reached in the program's body is a violation of the program. -/
theorem BodyFirst.violation {program : Program} {names : List String} {stmts : List Statement}
    {rule : RuleId} {closeBrace location : ConcreteSpec.Surface0.Span}
    (first : BodyFirst closeBrace names stmts rule location)
    (reaches : Reaches [] program.body names stmts) : Violation program rule := by
  induction first with
  | wildcard unnamed => exact .wildcard reaches unnamed
  | duplicate _ stale => exact .duplicate reaches stale
  | reserved _ _ bad => exact .reserved reaches bad
  | binding _ _ _ expr => exact .binding reaches expr.violation
  | next _ _ _ _ _ ih => exact ih reaches.step
  | result expr => exact .result reaches expr.violation
  | unreachable _ =>
    obtain ⟨acc, eq⟩ := go_reaches reaches []
    exact .unreachable ((not_reachable_iff _).mpr ⟨_, eq.trans rfl⟩)
  | fallthrough =>
    obtain ⟨acc, eq⟩ := go_reaches reaches []
    exact .fallthrough ((not_returns_iff _).mpr (eq.trans rfl))

theorem BodyFirst.unique {names : List String} {stmts : List Statement} {rule rule' : RuleId}
    {closeBrace location location' : ConcreteSpec.Surface0.Span}
    (first : BodyFirst closeBrace names stmts rule location)
    (first' : BodyFirst closeBrace names stmts rule' location') :
    rule = rule' ∧ location = location' := by
  induction first with
  | wildcard _ => cases first' <;> first | exact ⟨rfl, rfl⟩ | contradiction
  | duplicate _ _ => cases first' <;> first | exact ⟨rfl, rfl⟩ | contradiction
  | reserved _ _ _ => cases first' <;> first | exact ⟨rfl, rfl⟩ | contradiction
  | binding _ _ _ expr =>
    cases first' with
    | binding _ _ _ expr' => exact expr.unique expr'
    | next _ _ _ clean _ => exact (ExprFirst.clash clean expr).elim
    | _ => contradiction
  | next _ _ _ clean _ ih =>
    cases first' with
    | binding _ _ _ expr' => exact (ExprFirst.clash clean expr').elim
    | next _ _ _ _ rest' => exact ih rest'
    | _ => contradiction
  | result expr =>
    cases first' with
    | result expr' => exact expr.unique expr'
    | unreachable clean => exact (ExprFirst.clash clean expr).elim
  | unreachable clean =>
    cases first' with
    | result expr' => exact (ExprFirst.clash clean expr').elim
    | unreachable _ => exact ⟨rfl, rfl⟩
  | fallthrough => cases first'; exact ⟨rfl, rfl⟩

theorem FirstViolation.violation {program : Program} {rule : RuleId}
    {location : ConcreteSpec.Surface0.Span} (first : FirstViolation program rule location) :
    Violation program rule := by
  cases first with
  | entry unnamed => exact .entry unnamed
  | body _ body => exact body.violation .here

theorem FirstViolation.unique {program : Program} {rule rule' : RuleId}
    {location location' : ConcreteSpec.Surface0.Span} (first : FirstViolation program rule location)
    (first' : FirstViolation program rule' location') : rule = rule' ∧ location = location' := by
  cases first with
  | entry unnamed =>
    cases first' with
    | entry _ => exact ⟨rfl, rfl⟩
    | body named _ => exact (unnamed named).elim
  | body named body =>
    cases first' with
    | entry unnamed => exact (unnamed named).elim
    | body _ body' => exact body.unique body'

/-! ## Soundness -/

private theorem expr_complete (scope : Scope) {e : Expr} {rule : RuleId}
    (violation : ExprViolation (scope.map Prod.fst) e rule) (s : State) :
    ∃ cause, mirrorExpr scope s e = .error cause := by
  induction violation generalizing s with
  | suffix untyped =>
    unfold mirrorExpr
    simp only [untyped, not_false_eq_true, ↓reduceIte]
    exact ⟨_, rfl⟩
  | @unbound name span unbound =>
    unfold mirrorExpr
    rw [(lookup_eq_none scope name).mpr unbound]
    exact ⟨_, rfl⟩
  | left _ ih =>
    unfold mirrorExpr
    exact bind_error_of_left (ih s)
  | right _ ih =>
    unfold mirrorExpr
    refine bind_error_of_right fun ⟨_, _⟩ => ?_
    split
    exact bind_error_of_left (ih _)

private theorem clean_of_ok {scope : Scope} {s : State} {e : Expr} {out : Rhs × State}
    (ok : mirrorExpr scope s e = .ok out) : ExprClean (scope.map Prod.fst) e := fun _ violation => by
  obtain ⟨_, refused⟩ := expr_complete scope violation s
  rw [ok] at refused
  cases refused

private theorem expr_first (scope : Scope) (s : State) (e : Expr) {cause : RefusalCause}
    (refused : mirrorExpr scope s e = .error cause) :
    ∃ location, ExprFirst (scope.map Prod.fst) e cause.rule location ∧
      cause.primary = surfaceFileSpan location := by
  induction e generalizing s with
  | integer value suffix span =>
    unfold mirrorExpr at refused
    by_cases typed : Slice0Rules.ExpectedTypeLiteral suffix
    · simp [typed] at refused
    · simp only [typed, not_false_eq_true, ↓reduceIte, Except.error.injEq] at refused
      subst refused
      exact ⟨_, .suffix typed, rfl⟩
  | «local» name span =>
    unfold mirrorExpr at refused
    cases found : scope.lookup name with
    | some _ => simp [found] at refused
    | none =>
      simp only [found, Except.error.injEq] at refused
      subst refused
      exact ⟨_, .unbound ((lookup_eq_none scope name).mp found), rfl⟩
  | add lhs rhs operator ihL ihR =>
    unfold mirrorExpr at refused
    simp only [bind_eq_error] at refused
    rcases refused with left | ⟨⟨lhs', s₁⟩, leftOk, right⟩
    · obtain ⟨location, first, primary⟩ := ihL s left
      exact ⟨location, .left first, primary⟩
    · simp only at right
      rcases right with right | ⟨_, -, impossible⟩
      · obtain ⟨location, first, primary⟩ := ihR _ right
        exact ⟨location, .right (clean_of_ok leftOk) first, primary⟩
      · cases impossible

/-- Every refusal of surface preparation's body pass is the first violation of the statements,
reported at that violation's location. -/
private theorem body_first (stmts : List Statement) (scope : Scope) (s : State)
    {closeBrace : ConcreteSpec.Surface0.Span} {cause : RefusalCause}
    (refused : mirrorBody scope s closeBrace stmts = .error cause) :
    ∃ location, BodyFirst closeBrace (scope.map Prod.fst) stmts cause.rule location ∧
      cause.primary = surfaceFileSpan location := by
  induction stmts generalizing scope s with
  | nil =>
    unfold mirrorBody at refused
    cases refused
    exact ⟨_, .fallthrough, rfl⟩
  | cons stmt rest ih =>
    cases stmt with
    | bind binding span =>
      rcases bind_refused refused with ⟨unnamed, rfl⟩ | ⟨named, stale, rfl⟩ |
          ⟨named, fresh, bad, rfl⟩ | ⟨named, fresh, unreserved, expr | ⟨out, x, s', ok, after⟩⟩
      · exact ⟨_, .wildcard unnamed, rfl⟩
      · exact ⟨_, .duplicate named (fun h => h stale), rfl⟩
      · exact ⟨_, .reserved named fresh bad, rfl⟩
      · obtain ⟨location, first, primary⟩ := expr_first scope s binding.rhs expr
        exact ⟨location, .binding named fresh unreserved first, primary⟩
      · obtain ⟨location, first, primary⟩ := ih ((binding.name, x) :: scope) s' after
        exact ⟨location, .next named fresh unreserved (clean_of_ok ok) first, primary⟩
    | ret value span =>
      unfold mirrorBody at refused
      simp only [bind_eq_error] at refused
      rcases refused with expr | ⟨out, ok, after⟩
      · obtain ⟨location, first, primary⟩ := expr_first scope s value expr
        exact ⟨location, .result first, primary⟩
      · cases rest with
        | nil => cases after
        | cons next rest =>
          cases after
          exact ⟨_, .unreachable (clean_of_ok ok), rfl⟩

/-- **Surface-preparation soundness, with precedence.** Every refusal of surface preparation, for
either purpose, cites the program's first surface violation, and its primary span is that
violation's location. -/
theorem prepare_first (program : Program) (purpose : Purpose) {cause : RefusalCause}
    (refused : prepareSurface0 program purpose = .error cause) :
    ∃ location, FirstViolation program cause.rule location ∧
      cause.primary = surfaceFileSpan location := by
  rw [prepareSurface0_eq_mirror] at refused
  unfold mirrorPrepareSurface0 at refused
  by_cases entry : Slice0Rules.EntryName program.name
  · simp only [entry, ↓reduceIte, pure_bind] at refused
    obtain ⟨location, first, primary⟩ := body_first program.body [] _ refused
    exact ⟨location, .body entry first, primary⟩
  · simp only [entry, ↓reduceIte, error_bind, Except.error.injEq] at refused
    subst refused
    exact ⟨_, .entry entry, rfl⟩

/-- **Surface-preparation soundness.** Every refusal of surface preparation, for either purpose,
cites a rule the program violates. -/
theorem prepare_sound (program : Program) (purpose : Purpose) {cause : RefusalCause}
    (refused : prepareSurface0 program purpose = .error cause) : Violation program cause.rule :=
  let ⟨_, first, _⟩ := prepare_first program purpose refused
  first.violation

/-! ## Completeness -/

private theorem body_ok_reaches {closeBrace : ConcreteSpec.Surface0.Span} {names names' : List String}
    {stmts tail : List Statement} (reaches : Reaches names stmts names' tail) :
    ∀ {scope : Scope} {s : State} {p : EarlyProgram}, names = scope.map Prod.fst →
      mirrorBody scope s closeBrace stmts = .ok p →
      ∃ (scope' : Scope) (s' : State) (p' : EarlyProgram), names' = scope'.map Prod.fst ∧
        mirrorBody scope' s' closeBrace tail = .ok p' := by
  induction reaches with
  | here => exact fun eq ok => ⟨_, _, _, eq, ok⟩
  | bind _ ih =>
    intro scope s p eq ok
    obtain ⟨-, -, -, -, x, s', after⟩ := bind_ok ok
    exact ih (by rw [eq]; rfl) after

/-- **Surface-preparation completeness.** Every program that violates a surface rule is refused by
surface preparation, for either purpose. -/
theorem prepare_complete {program : Program} {rule : RuleId} (violation : Violation program rule)
    (purpose : Purpose) : ∃ cause, prepareSurface0 program purpose = .error cause := by
  rw [prepareSurface0_eq_mirror]
  cases prepared : mirrorPrepareSurface0 program with
  | error cause => exact ⟨cause, rfl⟩
  | ok p =>
    exfalso
    unfold mirrorPrepareSurface0 at prepared
    by_cases entry : Slice0Rules.EntryName program.name
    · simp only [entry, ↓reduceIte, pure_bind] at prepared
      have reach := fun {names' tail} (reaches : Reaches [] program.body names' tail) =>
        body_ok_reaches reaches (scope := []) rfl prepared
      cases violation with
      | entry unnamed => exact unnamed entry
      | wildcard reaches unnamed =>
        obtain ⟨_, _, _, _, ok⟩ := reach reaches
        exact unnamed (bind_ok ok).1
      | duplicate reaches stale =>
        obtain ⟨_, _, _, eq, ok⟩ := reach reaches
        exact stale (eq ▸ (bind_ok ok).2.1)
      | reserved reaches bad =>
        obtain ⟨_, _, _, _, ok⟩ := reach reaches
        exact bad (bind_ok ok).2.2.1
      | binding reaches bad =>
        obtain ⟨scope', s', _, eq, ok⟩ := reach reaches
        obtain ⟨out, expr⟩ := (bind_ok ok).2.2.2.1
        obtain ⟨_, refused⟩ := expr_complete scope' (eq ▸ bad) s'
        rw [expr] at refused
        cases refused
      | result reaches bad =>
        obtain ⟨scope', s', _, eq, ok⟩ := reach reaches
        obtain ⟨out, expr⟩ := (ret_ok ok).1
        obtain ⟨_, refused⟩ := expr_complete scope' (eq ▸ bad) s'
        rw [expr] at refused
        cases refused
      | unreachable dead =>
        obtain ⟨_, fails⟩ := (not_reachable_iff _).mp dead
        obtain ⟨_, _, _, _, _, reaches⟩ := reaches_of_unreachable _ [] [] fails
        obtain ⟨_, _, _, _, ok⟩ := reach reaches
        cases (ret_ok ok).2
      | fallthrough falls =>
        obtain ⟨_, reaches⟩ := reaches_of_fallthrough _ [] [] ((not_returns_iff _).mp falls)
        obtain ⟨_, _, _, _, ok⟩ := reach reaches
        unfold mirrorBody at ok
        cases ok
    · simp only [entry, ↓reduceIte, error_bind] at prepared
      cases prepared

/-- **Surface-preparation completeness, with precedence.** A program's first surface violation is
what surface preparation reports, for either purpose: its rule, at its location. -/
theorem prepare_first_complete {program : Program} {rule : RuleId}
    {location : ConcreteSpec.Surface0.Span} (first : FirstViolation program rule location)
    (purpose : Purpose) :
    ∃ cause, prepareSurface0 program purpose = .error cause ∧ cause.rule = rule ∧
      cause.primary = surfaceFileSpan location := by
  obtain ⟨cause, refused⟩ := prepare_complete first.violation purpose
  obtain ⟨_, reported, primary⟩ := prepare_first program purpose refused
  obtain ⟨sameRule, rfl⟩ := reported.unique first
  exact ⟨cause, refused, sameRule, primary⟩

/-- A program that violates a surface rule has a first violation. -/
theorem first_of_violation {program : Program} {rule : RuleId} (violation : Violation program rule) :
    ∃ rule' location, FirstViolation program rule' location := by
  obtain ⟨cause, refused⟩ := prepare_complete violation .admission
  obtain ⟨location, first, -⟩ := prepare_first program .admission refused
  exact ⟨_, location, first⟩

end Concrete.Frontend.SurfaceRefusals
