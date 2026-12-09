import Concrete.Frontend.Validate

/-!
# Surface-preparation refusals: soundness and completeness

Surface preparation (`SurfacePreparation.prepareSurface0`) checks the slice-0 surface rules of a
parsed program before Core checking, on both routes. `Violation program rule` is the
specification's verdict: the judgment of the registered rule `rule` fails on `program`, at the
entry name, at a binding or operand reached before any return, or on the whole body
(`Slice0Rules.ReachableBody`, `Slice0Rules.Returns`).

* `prepare_sound`: every refusal of surface preparation reports a surface cause whose rule the
  program violates.
* `prepare_complete`: every program that violates a surface rule is refused.

Within the stage, surface preparation reports the first violation in source order (the
[refusal-precedence decision](../../docs/decisions.md#decided-2026-11-28-refusal-precedence));
a program violating several surface rules is refused under one of them.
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
    (binding.name ∈ scope.map Prod.fst ∧ cause = .surface (.duplicateBinder binding.name binding.span)) ∨
    (¬ Slice0Rules.UnreservedLocal binding.name ∧
      cause = .surface (.reservedBinder binding.name binding.span)) ∨
    mirrorExpr scope s binding.rhs = .error cause ∨
    ∃ x s', mirrorBody ((binding.name, x) :: scope) s' closeBrace rest = .error cause := by
  unfold mirrorBody at refused
  by_cases named : Slice0Rules.NamedBinding binding.name
  · by_cases fresh : binding.name ∈ scope.map Prod.fst
    · simp only [named, fresh] at refused
      simp only [↓reduceIte, pure_bind, error_bind, Except.error.injEq] at refused
      exact .inr (.inl ⟨fresh, refused.symm⟩)
    · by_cases unreserved : Slice0Rules.UnreservedLocal binding.name
      · simp only [named, fresh, unreserved, ↓reduceIte,
          pure_bind, bind_eq_error] at refused
        rcases refused with expr | ⟨_, -, after⟩
        · exact .inr (.inr (.inr (.inl expr)))
        · exact .inr (.inr (.inr (.inr ⟨_, _, after⟩)))
      · simp only [named, fresh, unreserved, ↓reduceIte,
          pure_bind, error_bind, Except.error.injEq] at refused
        exact .inr (.inr (.inl ⟨unreserved, refused.symm⟩))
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

/-! ## Soundness -/

private theorem expr_sound (scope : Scope) (s : State) (e : Expr) {cause : RefusalCause}
    (refused : mirrorExpr scope s e = .error cause) :
    ExprViolation (scope.map Prod.fst) e cause.rule := by
  induction e generalizing s with
  | integer value suffix span =>
    unfold mirrorExpr at refused
    by_cases typed : Slice0Rules.ExpectedTypeLiteral suffix
    · simp [typed] at refused
    · simp only [typed, not_false_eq_true, ↓reduceIte, Except.error.injEq] at refused
      subst refused
      exact .suffix typed
  | «local» name span =>
    unfold mirrorExpr at refused
    cases found : scope.lookup name with
    | some _ => simp [found] at refused
    | none =>
      simp only [found, Except.error.injEq] at refused
      subst refused
      exact .unbound ((lookup_eq_none scope name).mp found)
  | add lhs rhs operator ihL ihR =>
    unfold mirrorExpr at refused
    simp only [bind_eq_error] at refused
    rcases refused with left | ⟨⟨lhs', s₁⟩, -, right⟩
    · exact .left (ihL s left)
    · simp only at right
      rcases right with right | ⟨_, -, impossible⟩
      · exact .right (ihR _ right)
      · cases impossible

/-- Every refusal of surface preparation's body pass, from a statement reached in the program's
body, is a violation of the cited rule. -/
private theorem body_sound (program : Program) (stmts : List Statement) (scope : Scope) (s : State)
    (reaches : Reaches [] program.body (scope.map Prod.fst) stmts) {cause : RefusalCause}
    (refused : mirrorBody scope s program.closeBrace stmts = .error cause) :
    Violation program cause.rule := by
  induction stmts generalizing scope s with
  | nil =>
    unfold mirrorBody at refused
    cases refused
    obtain ⟨acc, eq⟩ := go_reaches reaches []
    exact .fallthrough ((not_returns_iff _).mpr (eq.trans rfl))
  | cons stmt rest ih =>
    cases stmt with
    | bind binding span =>
      rcases bind_refused refused with ⟨named, rfl⟩ | ⟨fresh, rfl⟩ | ⟨unreserved, rfl⟩ | expr |
          ⟨x, s', after⟩
      · exact .wildcard reaches named
      · exact .duplicate reaches (fun h => h fresh)
      · exact .reserved reaches unreserved
      · exact .binding reaches (expr_sound scope s binding.rhs expr)
      · exact ih ((binding.name, x) :: scope) s' reaches.step after
    | ret value span =>
      unfold mirrorBody at refused
      simp only [bind_eq_error] at refused
      rcases refused with expr | ⟨out, -, after⟩
      · exact .result reaches (expr_sound scope s value expr)
      · cases rest with
        | nil => cases after
        | cons next rest =>
          cases after
          obtain ⟨acc, eq⟩ := go_reaches reaches []
          exact .unreachable ((not_reachable_iff _).mpr ⟨_, eq.trans rfl⟩)

/-- **Surface-preparation soundness.** Every refusal of surface preparation, for either purpose,
cites a rule the program violates. -/
theorem prepare_sound (program : Program) (purpose : Purpose) {cause : RefusalCause}
    (refused : prepareSurface0 program purpose = .error cause) : Violation program cause.rule := by
  rw [prepareSurface0_eq_mirror] at refused
  unfold mirrorPrepareSurface0 at refused
  by_cases entry : Slice0Rules.EntryName program.name
  · simp only [entry, ↓reduceIte, pure_bind] at refused
    exact body_sound program program.body [] _ .here refused
  · simp only [entry, ↓reduceIte, error_bind, Except.error.injEq] at refused
    subst refused
    exact .entry entry

/-! ## Completeness -/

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

end Concrete.Frontend.SurfaceRefusals
