import Concrete.Validation.Checker
import ConcreteSpec.StageInterface

/-! # Structural work bounds for the front end (brief-v2 step 5)

The front end's admission work is metered with the compiler's existing step-metered checker
(`Validation.Checker`, the monad behind the SSA work ticks): each metered function below mirrors a
specification function step for step, spending one step for each constructor it inspects and one
for each list element a lookup or membership test visits. Two facts tie the count to the actual
computation:

- the metered function reaches the same result as the original, success or refusal
  (`prepareSurface1W_outcome`);
- its cost, the exact step count `Validation.Checker.run` reports under any sufficient budget
  (`Validation.Checker.run_of_cost_le`), is bounded by the written size times the longest list
  any scan visits (`prepareSurface1W_cost`).

A step counts one comparison of two names or one constructor inspection; a name comparison is
linear in the shorter name. -/

namespace Concrete.Frontend.Work

open Concrete.Validation
open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Surface0
open ConcreteSpec.StageInterface ConcreteSpec.StageInterface.SurfacePreparation

variable {R α β : Type}

/-- A metered front-end computation refusing with `R`. -/
abbrev Work (R α : Type) := Checker R Unit α

/-- The verdict of an unmetered stage result. -/
def verdictOf : Except R α → Verdict R Unit α
  | .ok value => .ok value
  | .error r => .reject r ()

/-- Refuse without further work. -/
def refuse (r : R) : Work R α := .reject r ()

/-! ## Metered scans -/

/-- Membership: one step per element visited and one for the end of the list. -/
def memW [DecidableEq α] (x : α) : List α → Work R Bool
  | [] => .step fun () => .pure false
  | y :: ys => .step fun () => if x = y then .pure true else memW x ys

theorem memW_outcome [DecidableEq α] (x : α) (l : List α) :
    (memW (R := R) x l).outcome = .ok (decide (x ∈ l)) := by
  induction l with
  | nil => simp [memW, Checker.outcome]
  | cons y ys ih =>
    by_cases h : x = y
    · subst h; simp [memW, Checker.outcome]
    · simp only [memW, Checker.outcome, h, ↓reduceIte, ih, List.mem_cons]
      simp

theorem memW_cost [DecidableEq α] (x : α) (l : List α) : (memW (R := R) x l).cost ≤ l.length + 1 := by
  induction l with
  | nil => simp [memW, Checker.cost]
  | cons y ys ih =>
    simp only [memW, Checker.cost, List.length_cons]
    split
    · simp [Checker.cost]
    · omega

/-- `List.lookup`: one step per entry visited and one for the end of the list. -/
def listLookupW [BEq α] (a : α) : List (α × β) → Work R (Option β)
  | [] => .step fun () => .pure none
  | (k, b) :: l => .step fun () => if a == k then .pure (some b) else listLookupW a l

theorem listLookupW_outcome [BEq α] (a : α) (l : List (α × β)) :
    (listLookupW (R := R) a l).outcome = .ok (l.lookup a) := by
  induction l with
  | nil => simp [listLookupW, Checker.outcome, List.lookup]
  | cons head l ih =>
    obtain ⟨k, b⟩ := head
    cases h : a == k <;> simp [listLookupW, Checker.outcome, List.lookup, h, ih]

theorem listLookupW_cost [BEq α] (a : α) (l : List (α × β)) :
    (listLookupW (R := R) a l).cost ≤ l.length + 1 := by
  induction l with
  | nil => simp [listLookupW, Checker.cost]
  | cons head l ih =>
    obtain ⟨k, b⟩ := head
    simp only [listLookupW, Checker.cost, List.length_cons]
    split
    · simp [Checker.cost]
    · omega

/-! ## Preparation -/

/-- `name` is reserved (`¬ UnreservedLocalName`): three membership scans, all performed. -/
def reservedW (name : String) : Work R Bool :=
  (memW name ["main"]).bind fun main =>
  (memW name intrinsicNames).bind fun intrinsic =>
  (memW name builtinTypeNames).bind fun builtin =>
  .pure (main || intrinsic || builtin)

/-- The work of one reservation test. -/
def reservedWork : Nat := intrinsicNames.length + builtinTypeNames.length + 4

theorem reservedW_outcome (name : String) :
    (reservedW (R := R) name).outcome = .ok (decide ¬ UnreservedLocalName name) := by
  simp only [reservedW, Checker.outcome_bind, memW_outcome, Checker.outcome]
  by_cases hm : name = "main" <;> by_cases hi : name ∈ intrinsicNames <;>
    by_cases hb : name ∈ builtinTypeNames <;> simp [UnreservedLocalName, hm, hi, hb]

theorem reservedW_cost (name : String) : (reservedW (R := R) name).cost ≤ reservedWork := by
  unfold reservedW reservedWork
  refine Nat.le_trans (Checker.cost_bind_le (memW_cost name ["main"])
    (rest := intrinsicNames.length + builtinTypeNames.length + 2) fun _ _ => ?_) ?_
  · refine Nat.le_trans (Checker.cost_bind_le (memW_cost name intrinsicNames)
      (rest := builtinTypeNames.length + 1) fun _ _ => ?_) ?_
    · refine Nat.le_trans (Checker.cost_bind_le (memW_cost name builtinTypeNames)
        (rest := 0) fun _ _ => ?_) ?_
      · simp [Checker.cost]
      · omega
    · omega
  · simp only [List.length_cons, List.length_nil]
    omega

/-- `expr1`, one step per expression node and the scope scan of each written name. -/
def expr1W (scope : Scope) (s : State1) : Surface1.Expr → Work RefusalCause (Rhs1 × State1)
  | .integer n suffix span => .step fun () => match suffix with
    | none => .pure (.scalar (.atom ⟨.lit n, span⟩), s)
    | some _ => refuse (.surface (.integerSuffix span))
  | .local name span => .step fun () => (listLookupW name scope).bind fun
    | some x => .pure (.scalar (.atom ⟨.var x, span⟩), s)
    | none => refuse (.surface (.unknownLocal name span))
  | .move name _ nameSpan => .step fun () => (listLookupW name scope).bind fun
    | some x => .pure (.move x nameSpan, s)
    | none => refuse (.surface (.unknownLocal name nameSpan))
  | .construct name _ extent => .step fun () => .pure (.construct ⟨name⟩ extent, s)
  | .add left right site => .step fun () => (expr1W scope s left).bind fun (lhs, s) =>
    let (a, s) := if right.materialized then lhs.bindTemp s else lhs.asAtom s
    (expr1W scope s right).bind fun (rhs, s) =>
    let (b, s) := rhs.asAtom s
    .pure (.scalar (.add a b site), s)

/-- The written units of an expression: one per node. -/
def exprUnits : Surface1.Expr → Nat
  | .add left right _ => exprUnits left + exprUnits right + 1
  | _ => 1

theorem exprUnits_pos (e : Surface1.Expr) : 1 ≤ exprUnits e := by
  cases e <;> simp [exprUnits]

theorem expr1W_outcome (scope : Scope) (e : Surface1.Expr) :
    ∀ s, (expr1W scope s e).outcome = verdictOf (expr1 scope s e) := by
  induction e with
  | integer value suffix span =>
    intro s
    cases suffix <;> simp [expr1W, expr1, Checker.outcome, verdictOf, refuse,
      Core.Slice0Rules.ExpectedTypeLiteral, throw, throwThe, MonadExceptOf.throw]
  | «local» name span =>
    intro s
    simp only [expr1W, expr1, Checker.outcome, Checker.outcome_bind, listLookupW_outcome]
    cases scope.lookup name <;> rfl
  | move name keyword nameSpan =>
    intro s
    simp only [expr1W, expr1, Checker.outcome, Checker.outcome_bind, listLookupW_outcome]
    cases scope.lookup name <;> rfl
  | construct name nameSpan extent => intro s; rfl
  | add left right site ihl ihr =>
    intro s
    simp only [expr1W, expr1, Checker.outcome, Checker.outcome_bind, ihl s, bind, Except.bind]
    cases expr1 scope s left with
    | error r => rfl
    | ok pl =>
      obtain ⟨lhs, s₁⟩ := pl
      simp only [verdictOf]
      generalize (if right.materialized = true then lhs.bindTemp s₁ else lhs.asAtom s₁) = q
      obtain ⟨a, s₂⟩ := q
      simp only [ihr s₂]
      cases expr1 scope s₂ right <;> rfl

theorem expr1W_cost (scope : Scope) (e : Surface1.Expr) :
    ∀ s, (expr1W scope s e).cost ≤ exprUnits e * (scope.length + 2) := by
  induction e with
  | integer value suffix span =>
    intro s
    cases suffix <;> simp [expr1W, exprUnits, Checker.cost, refuse]
  | «local» name span =>
    intro s
    simp only [expr1W, exprUnits, Checker.cost, Nat.one_mul]
    refine Nat.succ_le_succ (Nat.le_trans (Checker.cost_bind_le (listLookupW_cost name scope)
      (rest := 0) fun v _ => ?_) ?_)
    · cases v <;> simp [Checker.cost, refuse]
    · omega
  | move name keyword nameSpan =>
    intro s
    simp only [expr1W, exprUnits, Checker.cost, Nat.one_mul]
    refine Nat.succ_le_succ (Nat.le_trans (Checker.cost_bind_le (listLookupW_cost name scope)
      (rest := 0) fun v _ => ?_) ?_)
    · cases v <;> simp [Checker.cost, refuse]
    · omega
  | construct name nameSpan extent => intro s; simp [expr1W, exprUnits, Checker.cost]
  | add left right site ihl ihr =>
    intro s
    simp only [expr1W, exprUnits, Checker.cost]
    have hK : 1 ≤ scope.length + 2 := by omega
    refine Nat.le_trans (Nat.succ_le_succ (Checker.cost_bind_le (ihl s)
      (rest := exprUnits right * (scope.length + 2)) fun p _ => ?_)) ?_
    · obtain ⟨lhs, s₁⟩ := p
      dsimp only
      generalize (if right.materialized = true then lhs.bindTemp s₁ else lhs.asAtom s₁) = q
      obtain ⟨a, s₂⟩ := q
      dsimp only
      refine Nat.le_trans (Checker.cost_bind_le (ihr s₂) (rest := 0) fun p _ => ?_) (by omega)
      obtain ⟨rhs, s₃⟩ := p
      simp [Checker.cost]
    · rw [Nat.add_mul, Nat.add_mul, Nat.one_mul]
      omega

/-- `binder`: the freshness scan over declared structs and earlier locals, then the reservation
test. -/
def binderW (decls : List String) (scope : Scope) (name : String) (span : Surface0.Span) :
    Work RefusalCause (Option String) :=
  .step fun () =>
    if name = "_" then .pure none
    else (memW name (decls ++ scope.map Prod.fst)).bind fun taken =>
      if taken then refuse (.surface (.duplicateBinder name span))
      else (reservedW name).bind fun reserved =>
        if reserved then refuse (.surface (.reservedBinder name span)) else .pure (some name)

theorem binderW_outcome (decls : List String) (scope : Scope) (name : String) (span : Surface0.Span) :
    (binderW decls scope name span).outcome = verdictOf (binder decls scope name span) := by
  unfold binderW binder
  by_cases hw : name = "_"
  · simp [hw, Checker.outcome, verdictOf]
  · simp only [Checker.outcome, hw, ↓reduceIte, Checker.outcome_bind, memW_outcome]
    by_cases hf : name ∈ decls ++ scope.map Prod.fst
    · simp [hf, Core.Slice0Rules.FreshLocal, verdictOf, refuse, Checker.outcome]
    · simp only [hf, decide_false, Bool.false_eq_true, ↓reduceIte, Checker.outcome_bind,
        reservedW_outcome]
      by_cases hr : UnreservedLocalName name
      · simp [hf, hr, Core.Slice0Rules.FreshLocal, Core.Slice0Rules.UnreservedLocal, verdictOf,
          Checker.outcome]
      · simp [hf, hr, Core.Slice0Rules.FreshLocal, Core.Slice0Rules.UnreservedLocal, verdictOf,
          refuse, Checker.outcome]

theorem binderW_cost (decls : List String) (scope : Scope) (name : String) (span : Surface0.Span) :
    (binderW decls scope name span).cost ≤ decls.length + scope.length + reservedWork + 2 := by
  unfold binderW
  simp only [Checker.cost]
  split
  · simp [Checker.cost]
  · refine Nat.succ_le_succ (Nat.le_trans (Checker.cost_bind_le
      (memW_cost name (decls ++ scope.map Prod.fst)) (rest := reservedWork) fun taken _ => ?_) ?_)
    · cases taken
      · simp only [Bool.false_eq_true, ↓reduceIte]
        refine Nat.le_trans (Checker.cost_bind_le (reservedW_cost name) (rest := 0) fun r _ => ?_)
          (by omega)
        cases r <;> simp [Checker.cost, refuse]
      · simp [Checker.cost, refuse]
    · simp only [List.length_append, List.length_map]
      omega

/-- `annotation`: a declared-struct annotation scans the declarations. -/
def annotationW (decls : List String) (context : CoreContext) (position : Nat)
    (span : Surface0.Span) : Ty → Work RefusalCause StraightType
  | .scalar (.int .u8) => .step fun () => .pure .u8
  | .struct name => .step fun () => (memW name.text decls).bind fun declared =>
    if declared then .pure (.nominal name) else refuse (structUndeclared context position name.text span)
  | _ => .step fun () => refuse (.parser .outsideProduction span)

theorem annotationW_outcome (decls : List String) (context : CoreContext) (position : Nat)
    (span : Surface0.Span) (ty : Ty) :
    (annotationW decls context position span ty).outcome =
      verdictOf (annotation decls context position span ty) := by
  unfold annotationW annotation
  split
  · rfl
  · rename_i name
    simp only [Checker.outcome, Checker.outcome_bind, memW_outcome]
    by_cases h : name.text ∈ decls <;> simp [h, verdictOf, refuse, Checker.outcome]
  · simp [Checker.outcome, verdictOf, refuse]

theorem annotationW_cost (decls : List String) (context : CoreContext) (position : Nat)
    (span : Surface0.Span) (ty : Ty) :
    (annotationW decls context position span ty).cost ≤ decls.length + 2 := by
  unfold annotationW
  split
  · simp [Checker.cost]
  · rename_i name
    simp only [Checker.cost]
    refine Nat.succ_le_succ (Nat.le_trans (Checker.cost_bind_le (memW_cost name.text decls)
      (rest := 0) fun d _ => ?_) (by omega))
    cases d <;> simp [Checker.cost, refuse]
  · simp [Checker.cost, refuse]

/-- `body1`, one step per statement. -/
def body1W (decls : List String) (declarations : List (Name × Surface0.Span))
    (context : CoreContext) (closeBrace : Surface0.Span) :
    Scope → State1 → List Surface1.Statement → Work RefusalCause StraightProgram
  | _, _, [] => .step fun () => refuse (.surface (.fallthrough closeBrace))
  | scope, s, .bind name (.typed ty tySpan) rhs nameSpan _ _ :: rest => .step fun () =>
    (binderW decls scope name nameSpan).bind fun bound =>
    (annotationW decls context s.bindings.length tySpan ty).bind fun ty =>
    (expr1W scope s rhs).bind fun (rhs, s) =>
    match bound with
    | none =>
      body1W decls declarations context closeBrace scope
        (s.emit (.bind .wild ty rhs.expr) rhs.span nameSpan rhs.operands (.unnamed none)) rest
    | some written =>
      let (x, s) := s.fresh
      body1W decls declarations context closeBrace ((written, x) :: scope)
        (s.emit (.bind (.name x) ty rhs.expr) rhs.span nameSpan rhs.operands (.named ⟨written⟩)) rest
  | scope, s, .bind name (.destructure _) rhs nameSpan _ _ :: rest => .step fun () =>
    (memW name decls).bind fun declared =>
    if declared then
      (expr1W scope s rhs).bind fun (rhs, s) =>
      body1W decls declarations context closeBrace scope
        (s.emit (.destructure ⟨name⟩ rhs.expr) rhs.span nameSpan rhs.operands (.unnamed none)) rest
    else refuse (structUndeclared context s.bindings.length name nameSpan)
  | scope, s, .ret value _ span :: rest => .step fun () =>
    (expr1W scope s value).bind fun (rhs, s) =>
    let (ret, s) := rhs.asAtom s
    match rest with
    | next :: _ => refuse (.surface (.unreachable next.span))
    | [] => .pure ⟨declarations, s.bindings.reverse, .ret ret.atom ret.span, span⟩
  | _, s, .call name site _ :: rest => .step fun () =>
    if name = "abort" then
      match rest with
      | next :: _ => refuse (.surface (.unreachable next.span))
      | [] => .pure ⟨declarations, s.bindings.reverse, .abort, site⟩
    else refuse (.surface (.unknownLocal name site))

/-- The written units of a statement: the statement itself, its binder and annotation or its
pattern name, and its operand's nodes. -/
def stmtUnits : Surface1.Statement → Nat
  | .bind _ _ rhs _ _ _ => exprUnits rhs + 3
  | .ret value _ _ => exprUnits value + 1
  | .call .. => 1

/-- The written units of a body: its statements' and the end of the body. -/
def bodyUnits (body : List Surface1.Statement) : Nat :=
  (body.map stmtUnits).sum + 1

theorem body1W_outcome (decls : List String) (declarations : List (Name × Surface0.Span))
    (context : CoreContext) (closeBrace : Surface0.Span) (body : List Surface1.Statement) :
    ∀ scope s, (body1W decls declarations context closeBrace scope s body).outcome =
      verdictOf (body1 decls declarations context closeBrace scope s body) := by
  induction body with
  | nil => intro scope s; rfl
  | cons stmt rest ih =>
    intro scope s
    cases stmt with
    | bind name tail rhs nameSpan rhsSpan span =>
      cases tail with
      | typed ty tySpan =>
        simp only [body1W, body1, Checker.outcome, Checker.outcome_bind, binderW_outcome,
          bind, Except.bind]
        cases binder decls scope name nameSpan with
        | error r => rfl
        | ok bound =>
          simp only [verdictOf, annotationW_outcome]
          cases annotation decls context s.bindings.length tySpan ty with
          | error r => rfl
          | ok sty =>
            simp only [verdictOf, expr1W_outcome]
            cases expr1 scope s rhs with
            | error r => rfl
            | ok pe =>
              obtain ⟨r, s₁⟩ := pe
              cases bound with
              | none => exact ih _ _
              | some written => exact ih _ _
      | destructure close =>
        simp only [body1W, body1, Checker.outcome, Checker.outcome_bind, memW_outcome,
          bind, Except.bind]
        by_cases hd : name ∈ decls
        · simp only [hd, decide_true, ↓reduceIte, Checker.outcome_bind, expr1W_outcome]
          cases expr1 scope s rhs with
          | error r => rfl
          | ok pe =>
            obtain ⟨r, s₁⟩ := pe
            exact ih _ _
        · simp [hd, verdictOf, refuse, Checker.outcome, throw, throwThe, MonadExceptOf.throw]
    | ret value operand span =>
      simp only [body1W, body1, Checker.outcome, Checker.outcome_bind, expr1W_outcome,
        bind, Except.bind]
      cases expr1 scope s value with
      | error r => rfl
      | ok pe =>
        obtain ⟨r, s₁⟩ := pe
        cases rest <;> rfl
    | call name site span =>
      simp only [body1W, body1, Checker.outcome]
      by_cases hn : name = "abort"
      · subst hn
        cases rest <;> rfl
      · simp [hn, verdictOf, refuse, Checker.outcome, bind, Except.bind, throw, throwThe,
          MonadExceptOf.throw]

/-- Each written unit of a body costs at most one scan over the declared structs, the locals in
scope and the statements still to come, plus the reservation test. -/
theorem body1W_cost (decls : List String) (declarations : List (Name × Surface0.Span))
    (context : CoreContext) (closeBrace : Surface0.Span) (body : List Surface1.Statement) :
    ∀ scope s, (body1W decls declarations context closeBrace scope s body).cost ≤
      bodyUnits body * (decls.length + scope.length + body.length + reservedWork + 2) := by
  induction body with
  | nil => intro scope s; simp [body1W, bodyUnits, Checker.cost, refuse]
  | cons stmt rest ih =>
    intro scope s
    have hunits : bodyUnits (stmt :: rest) = stmtUnits stmt + bodyUnits rest := by
      simp [bodyUnits, List.sum_cons]; omega
    rw [hunits, List.length_cons]
    generalize hK : decls.length + scope.length + (rest.length + 1) + reservedWork + 2 = K
    have hrest : ∀ scope' s', scope'.length ≤ scope.length + 1 →
        (body1W decls declarations context closeBrace scope' s' rest).cost ≤ bodyUnits rest * K :=
      fun scope' s' hle => Nat.le_trans (ih scope' s') (Nat.mul_le_mul_left _ (by omega))
    have hexpr : ∀ e s', (expr1W scope s' e).cost ≤ exprUnits e * K := fun e s' =>
      Nat.le_trans (expr1W_cost scope e s') (Nat.mul_le_mul_left _ (by omega))
    cases stmt with
    | bind name tail rhs nameSpan rhsSpan span =>
      cases tail with
      | typed ty tySpan =>
        simp only [body1W, Checker.cost, stmtUnits]
        refine Nat.le_trans (Nat.succ_le_succ (Checker.cost_bind_le (binderW_cost decls scope name nameSpan)
          (rest := decls.length + 2 + (exprUnits rhs * K + bodyUnits rest * K)) fun bound _ => ?_)) ?_
        · refine Checker.cost_bind_le (annotationW_cost decls context s.bindings.length tySpan ty)
            fun sty _ => ?_
          refine Checker.cost_bind_le (hexpr rhs s) fun p _ => ?_
          obtain ⟨r, s₁⟩ := p
          cases bound with
          | none => exact hrest _ _ (Nat.le_succ _)
          | some written => exact hrest _ _ (by simp)
        · rw [Nat.add_mul, Nat.add_mul]
          omega
      | destructure close =>
        simp only [body1W, Checker.cost, stmtUnits]
        refine Nat.le_trans (Nat.succ_le_succ (Checker.cost_bind_le (memW_cost name decls)
          (rest := exprUnits rhs * K + bodyUnits rest * K) fun declared _ => ?_)) ?_
        · cases declared
          · simp [Checker.cost, refuse]
          · refine Checker.cost_bind_le (hexpr rhs s) fun p _ => ?_
            obtain ⟨r, s₁⟩ := p
            exact hrest _ _ (Nat.le_succ _)
        · rw [Nat.add_mul, Nat.add_mul]
          omega
    | ret value operand span =>
      simp only [body1W, Checker.cost, stmtUnits]
      refine Nat.le_trans (Nat.succ_le_succ (Checker.cost_bind_le (hexpr value s) (rest := 0)
        fun p _ => ?_)) ?_
      · obtain ⟨r, s₁⟩ := p
        cases rest <;> simp [Checker.cost, refuse]
      · rw [Nat.add_mul, Nat.add_mul]
        omega
    | call name site span =>
      simp only [body1W, Checker.cost, stmtUnits]
      rw [Nat.add_mul, Nat.one_mul]
      split
      · cases rest <;> simp only [Checker.cost, refuse] <;> omega
      · simp only [Checker.cost, refuse]
        omega

/-- `bodyContext`: one step per statement up to the first terminator. -/
def bodyContextW : List Surface1.Statement → Work RefusalCause CoreContext
  | [] => .step fun () => .pure .returning
  | .ret .. :: _ => .step fun () => .pure .returning
  | .call name .. :: rest => .step fun () =>
    if name = "abort" then .pure .aborting else bodyContextW rest
  | .bind .. :: rest => .step fun () => bodyContextW rest

theorem bodyContextW_outcome (body : List Surface1.Statement) :
    (bodyContextW body).outcome = .ok (bodyContext body) := by
  induction body with
  | nil => rfl
  | cons stmt rest ih =>
    cases stmt with
    | call name _ _ =>
      by_cases h : name = "abort" <;> simp [bodyContextW, bodyContext, Checker.outcome, ih, h]
    | _ => simp [bodyContextW, bodyContext, Checker.outcome, ih]

theorem bodyContextW_cost (body : List Surface1.Statement) :
    (bodyContextW body).cost ≤ body.length + 1 := by
  induction body with
  | nil => simp [bodyContextW, Checker.cost]
  | cons stmt rest ih =>
    cases stmt with
    | call name _ _ =>
      by_cases h : name = "abort" <;> simp [bodyContextW, Checker.cost, h] <;> omega
    | _ => simp [bodyContextW, Checker.cost] <;> omega

/-- `declsChecked`: one step, one scan of the earlier names and one reservation test per
declaration. -/
def declsCheckedW (context : CoreContext) : List String → Nat → List Surface1.Decl → Work RefusalCause Unit
  | _, _, [] => .pure ()
  | seen, index, d :: rest => .step fun () => (memW d.name seen).bind fun repeated =>
    if repeated then refuse (declRefusal context d (.duplicateStructName index ⟨d.name⟩))
    else (reservedW d.name).bind fun reserved =>
      if reserved then refuse (declRefusal context d (.reservedStructName index ⟨d.name⟩))
      else declsCheckedW context (d.name :: seen) (index + 1) rest

theorem declsCheckedW_outcome (context : CoreContext) (decls : List Surface1.Decl) :
    ∀ seen index, (declsCheckedW context seen index decls).outcome =
      verdictOf (declsChecked context seen index decls) := by
  induction decls with
  | nil => intro _ _; rfl
  | cons d rest ih =>
    intro seen index
    by_cases hd : d.name ∈ seen
    · simp [declsCheckedW, declsChecked, Checker.outcome_bind, memW_outcome, hd, verdictOf, refuse,
        Checker.outcome]
    · simp only [declsCheckedW, declsChecked, Checker.outcome, Checker.outcome_bind, memW_outcome, hd,
        decide_false, Bool.false_eq_true, ↓reduceIte, reservedW_outcome]
      by_cases h : UnreservedLocalName d.name
      · simp only [h, not_true_eq_false, decide_false, Bool.false_eq_true, ↓reduceIte]
        exact ih _ _
      · simp [h, verdictOf, refuse, Checker.outcome]

/-- One declaration's work: its step, the scan of at most `bound` earlier names, and the
reservation test. -/
theorem declsCheckedW_cost (context : CoreContext) (decls : List Surface1.Decl) (bound : Nat) :
    ∀ seen index, seen.length + decls.length ≤ bound →
      (declsCheckedW context seen index decls).cost ≤ decls.length * (bound + reservedWork + 2) := by
  induction decls with
  | nil => intro _ _ _; simp [declsCheckedW, Checker.cost]
  | cons d rest ih =>
    intro seen index hb
    simp only [List.length_cons] at hb
    simp only [declsCheckedW, Checker.cost, List.length_cons, Nat.add_mul, Nat.one_mul]
    refine Nat.le_trans (Nat.succ_le_succ (Checker.cost_bind_le (memW_cost d.name seen)
      (rest := reservedWork + rest.length * (bound + reservedWork + 2)) fun r _ => ?_)) (by omega)
    cases r
    · simp only [Bool.false_eq_true, ↓reduceIte]
      refine Checker.cost_bind_le (reservedW_cost d.name) fun r _ => ?_
      cases r
      · exact ih (d.name :: seen) (index + 1) (by simp only [List.length_cons]; omega)
      · simp [Checker.cost, refuse]
    · simp [Checker.cost, refuse]

/-- `prepareSurface1`, metered. -/
def prepareSurface1W (src : Surface1.SourceProgram) : Work RefusalCause StraightProgram :=
  (bodyContextW src.body).bind fun context =>
  (declsCheckedW context [] 0 src.decls).bind fun () =>
  .step fun () =>
    if src.name = "main" then
      body1W src.declNames (src.decls.map fun d => (⟨d.name⟩, d.nameSpan)) context src.closeBrace
        [] {} src.body
    else refuse (.surface (.unexpectedEntry src.nameSpan))

/-- The written units of a program: its declarations, the context scan over its statements, the
entry name and its body's units. -/
def prepareUnits (src : Surface1.SourceProgram) : Nat :=
  src.decls.length + src.body.length + 2 + bodyUnits src.body

/-- The longest scan of preparation: the declared structs, every local the body can bind, and
the reservation test. -/
def prepareScan (src : Surface1.SourceProgram) : Nat :=
  2 * src.decls.length + src.body.length + reservedWork + 2

/-- **Metered preparation reaches preparation's result**, success or refusal. -/
theorem prepareSurface1W_outcome (src : Surface1.SourceProgram) (purpose : Purpose) :
    (prepareSurface1W src).outcome = verdictOf (prepareSurface1 src purpose) := by
  simp only [prepareSurface1W, prepareSurface1, Checker.outcome_bind, bodyContextW_outcome,
    declsCheckedW_outcome, bind, Except.bind]
  cases declsChecked (bodyContext src.body) [] 0 src.decls with
  | error r => rfl
  | ok u =>
    simp only [verdictOf, Checker.outcome]
    by_cases hm : src.name = "main"
    · simp only [hm, ↓reduceIte, Core.Slice0Rules.EntryName]
      exact body1W_outcome _ _ _ _ _ [] {}
    · simp [hm, Core.Slice0Rules.EntryName, refuse, Checker.outcome, throw, throwThe,
        MonadExceptOf.throw]

/-- **Structural work bound of preparation**, on success and refusal alike: at most
`prepareScan src` steps per written unit. -/
theorem prepareSurface1W_cost (src : Surface1.SourceProgram) :
    (prepareSurface1W src).cost ≤ prepareUnits src * prepareScan src := by
  unfold prepareSurface1W prepareUnits prepareScan
  generalize hK : 2 * src.decls.length + src.body.length + reservedWork + 2 = K
  have hbody : ∀ context, (body1W src.declNames (src.decls.map fun d => (⟨d.name⟩, d.nameSpan))
      context src.closeBrace [] {} src.body).cost ≤ bodyUnits src.body * K := fun context =>
    Nat.le_trans (body1W_cost _ _ _ _ _ [] {}) (Nat.mul_le_mul_left _ (by
      simp [Surface1.SourceProgram.declNames]; omega))
  refine Nat.le_trans (Checker.cost_bind_le (bodyContextW_cost src.body)
    (rest := src.decls.length * (src.decls.length + reservedWork + 2) + (bodyUnits src.body * K + 1))
    fun context _ => ?_) ?_
  · refine Checker.cost_bind_le (declsCheckedW_cost context src.decls src.decls.length [] 0
      (by simp)) fun _ _ => ?_
    simp only [Checker.cost]
    refine Nat.succ_le_succ ?_
    split
    · exact hbody context
    · simp [Checker.cost, refuse]
  · have h1 : src.decls.length * (src.decls.length + reservedWork + 2) ≤ src.decls.length * K :=
      Nat.mul_le_mul_left _ (by omega)
    have h2 : src.body.length ≤ src.body.length * K := Nat.le_mul_of_pos_right _ (by omega)
    rw [Nat.add_mul, Nat.add_mul, Nat.add_mul]
    omega

/-- Under the structural budget, the step-metered run of preparation reports its result and exact
cost; no larger budget changes either. -/
theorem prepareSurface1W_run (src : Surface1.SourceProgram) (purpose : Purpose) {budget : Nat}
    (enough : prepareUnits src * prepareScan src ≤ budget) :
    (prepareSurface1W src).run budget =
      (verdictOf (prepareSurface1 src purpose), (prepareSurface1W src).cost) := by
  rw [Checker.run_of_cost_le _ (Nat.le_trans (prepareSurface1W_cost src) enough),
    prepareSurface1W_outcome src purpose]

end Concrete.Frontend.Work
