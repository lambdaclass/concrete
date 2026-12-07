import ConcreteSpec.Proofs.Basics
import ConcreteSpec.Proofs.Slice1
import ConcreteSpec.Spec.Slice1SourceSemantics
import ConcreteSpec.StageInterface

/-! # Slice 1 source and Core execution agree: expressions

The source evaluator (`Slice1Source.evalExpr`) evaluates a written expression by name. Core runs
the bindings that `expr1` emits for it, where names are resolved to variables and operands are
materialized into `u8` temporaries, and then the pending operand. `expr_sim` proves that these
simulate the source evaluation: the first trapping binding traps as the source does, at the same
written operation; otherwise the bindings run and the pending operand simulates the source value.

The simulation relates the two environments through the preparation scope (`Inv`): each written
name in scope and its variable hold related values, or are both moved. Core typing gives what the
source checks dynamically and Core does not (a temporary's `u8` annotation); a stuck Core
evaluation constrains nothing, since Core safety (`execStmt_safe`) excludes it. -/

namespace ConcreteSpec.Proofs.Surface1Execution

open ConcreteSpec.StageInterface
open ConcreteSpec.StageInterface.SurfacePreparation
open ConcreteSpec.Core (AList)

/-- The source environment. -/
abbrev SEnv := Slice1Source.Env

/-- A source value and the Core value it denotes. -/
inductive ValRel : Slice1Source.Value → Val → Prop
  | byte (n : Int) : ValRel (.byte n) (.scalar (.int .u8 n))
  | struct (name : String) : ValRel (.emptyStruct name) (.struct ⟨name⟩ [])

/-- A source slot and its Core slot: related values, or both moved. -/
inductive SlotRel : Option Slice1Source.Value → Slot → Prop
  | val {v cv} : ValRel v cv → SlotRel (some v) (.val cv)
  | moved : SlotRel none .moved

/-- The environments agree on every name in scope. The scope maps distinct names to distinct
variables, all below the next fresh variable. -/
structure Inv (scope : Scope) (next : Nat) (senv : SEnv) (cenv : Env) : Prop where
  slot : ∀ name x, scope.lookup name = some x →
    ∃ sl cl, AList.lookup senv name = some sl ∧ AList.lookup cenv x = some cl ∧ SlotRel sl cl
  lt : ∀ name x, scope.lookup name = some x → x.id < next
  inj : ∀ n₁ n₂ x, scope.lookup n₁ = some x → scope.lookup n₂ = some x → n₁ = n₂

/-- Every declared struct is linear, as every Slice 1 declaration is. -/
def Linear (Δ : Decls) : Prop := ∀ d ∈ Δ, d.copy = false

theorem struct_not_copy {Δ : Decls} (hΔ : Linear Δ) (s : Name) (fs : List (Name × Scalar)) :
    (Val.struct s fs).isCopy Δ = false := by
  show (match findDecl Δ s with | some d => d.copy | none => false) = false
  cases hd : findDecl Δ s with
  | none => rfl
  | some d =>
    unfold findDecl at hd
    exact hΔ d (List.mem_of_find?_eq_some hd)

/-! ### The invariant under environment changes -/

theorem Inv.mono {scope : Scope} {n m : Nat} {senv : SEnv} {cenv : Env}
    (h : Inv scope n senv cenv) (hle : n ≤ m) : Inv scope m senv cenv :=
  ⟨h.slot, fun name x hx => Nat.lt_of_lt_of_le (h.lt name x hx) hle, h.inj⟩

/-- A Core binding of a variable outside the scope leaves the invariant. -/
theorem Inv.push {scope : Scope} {n : Nat} {senv : SEnv} {cenv : Env} {t : Var} (sl : Slot)
    (h : Inv scope n senv cenv) (ht : n ≤ t.id) : Inv scope n senv ((t, sl) :: cenv) := by
  refine ⟨fun name x hx => ?_, h.lt, h.inj⟩
  obtain ⟨sl', cl, hs, hc, hr⟩ := h.slot name x hx
  have hne : t ≠ x := fun e => by have := h.lt name x hx; rw [← e] at this; omega
  refine ⟨sl', cl, hs, ?_, hr⟩
  simp only [AList.lookup_cons, hne, ↓reduceIte]
  exact hc

/-- Moving a name out moves its variable out. -/
theorem Inv.move {scope : Scope} {n : Nat} {senv : SEnv} {cenv : Env} {name : String} {x : Var}
    (h : Inv scope n senv cenv) (hx : scope.lookup name = some x) :
    Inv scope n (AList.update senv name (fun _ => none)) (AList.update cenv x (fun _ => .moved)) := by
  refine ⟨fun name' x' hx' => ?_, h.lt, h.inj⟩
  obtain ⟨sl, cl, hs, hc, hr⟩ := h.slot name' x' hx'
  by_cases heq : name' = name
  · subst heq
    rw [hx] at hx'
    cases hx'
    refine ⟨none, .moved, ?_, ?_, .moved⟩
    · simp only [AList.lookup_update, ↓reduceIte, hs, Option.map_some]
    · simp only [AList.lookup_update, ↓reduceIte, hc, Option.map_some]
  · have hne : x' ≠ x := fun e => heq (h.inj name' name x (e ▸ hx') hx)
    refine ⟨sl, cl, ?_, ?_, hr⟩
    · simp only [AList.lookup_update, heq, ↓reduceIte]; exact hs
    · simp only [AList.lookup_update, hne, ↓reduceIte]; exact hc

theorem lookup_cons_ne {k k' : String} {v : Var} {scope : Scope} (h : k ≠ k') :
    ((k', v) :: scope).lookup k = scope.lookup k := by
  have hb : (k == k') = false := by simp [h]
  simp only [List.lookup, hb]

theorem lookup_cons_self {k : String} {v : Var} {scope : Scope} :
    ((k, v) :: scope).lookup k = some v := by
  simp [List.lookup]

/-- A fresh name bound to the next variable, with related values on both sides. -/
theorem Inv.bind {scope : Scope} {n : Nat} {senv : SEnv} {cenv : Env} {name : String}
    {v : Slice1Source.Value} {cv : Val}
    (h : Inv scope n senv cenv) (hfresh : scope.lookup name = none) (hv : ValRel v cv) :
    Inv ((name, ⟨n⟩) :: scope) (n + 1) ((name, some v) :: senv) ((⟨n⟩, .val cv) :: cenv) := by
  refine ⟨fun name' x' hx' => ?_, fun name' x' hx' => ?_, fun n₁ n₂ x h₁ h₂ => ?_⟩
  · by_cases heq : name' = name
    · subst heq
      rw [lookup_cons_self] at hx'
      cases hx'
      refine ⟨some v, .val cv, ?_, ?_, .val hv⟩
      · simp only [AList.lookup_cons, ↓reduceIte]
      · simp only [AList.lookup_cons, ↓reduceIte]
    · rw [lookup_cons_ne heq] at hx'
      obtain ⟨sl, cl, hs, hc, hr⟩ := h.slot name' x' hx'
      have hlt := h.lt name' x' hx'
      have hne : (⟨n⟩ : Var) ≠ x' := fun e => by rw [← e] at hlt; exact Nat.lt_irrefl _ hlt
      refine ⟨sl, cl, ?_, ?_, hr⟩
      · simp only [AList.lookup_cons, Ne.symm heq, ↓reduceIte]; exact hs
      · simp only [AList.lookup_cons, hne, ↓reduceIte]; exact hc
  · by_cases heq : name' = name
    · subst heq
      rw [lookup_cons_self] at hx'
      cases hx'
      exact Nat.lt_succ_self n
    · rw [lookup_cons_ne heq] at hx'
      exact Nat.lt_succ_of_lt (h.lt name' x' hx')
  · by_cases e₁ : n₁ = name <;> by_cases e₂ : n₂ = name
    · rw [e₁, e₂]
    · subst e₁
      rw [lookup_cons_self] at h₁
      cases h₁
      rw [lookup_cons_ne e₂] at h₂
      have := h.lt n₂ _ h₂
      exact absurd this (Nat.lt_irrefl n)
    · subst e₂
      rw [lookup_cons_self] at h₂
      cases h₂
      rw [lookup_cons_ne e₁] at h₁
      have := h.lt n₁ _ h₁
      exact absurd this (Nat.lt_irrefl n)
    · rw [lookup_cons_ne e₁] at h₁
      rw [lookup_cons_ne e₂] at h₂
      exact h.inj n₁ n₂ x h₁ h₂

/-! ### Reads -/

/-- How a Core evaluation relates to the source evaluation of the same written operation: equal
values with agreeing environments, or the same trap at the operation's written span. A
constructor of an undeclared struct is a source type error that Core does not check; Core typing
excludes it. A stuck Core evaluation constrains nothing: Core safety excludes it. -/
def ExprSim (decls : List String) (scope : Scope) (next : Nat)
    (src : Except Slice1Source.Fault (Slice1Source.Value × SEnv)) (core : R (Val × Env))
    (span : Surface0.Span) : Prop :=
  match core with
  | .ok (cv, cenv') =>
    (∃ sv senv', src = .ok (sv, senv') ∧ ValRel sv cv ∧ Inv scope next senv' cenv') ∨
      ∃ name, cv = .struct ⟨name⟩ [] ∧ decls.contains name = false ∧ src = .error (.stuck .typeError)
  | .trap k => src = .error (.trap k span)
  | .stuck _ => True

/-- A read of a name in scope reads its variable, in the same mode. -/
theorem read_sim {Δ : Decls} (hΔ : Linear Δ) (decls : List String) {scope : Scope} {n : Nat}
    {senv : SEnv} {cenv : Env} {name : String} {x : Var}
    (h : Inv scope n senv cenv) (hx : scope.lookup name = some x) (mv : Bool) (span : Surface0.Span) :
    ExprSim decls scope n (Slice1Source.read senv name mv) (readVar Δ cenv x mv) span := by
  obtain ⟨sl, cl, hs, hc, hr⟩ := h.slot name x hx
  cases hr with
  | moved => simp [ExprSim, readVar, hc]
  | val hv =>
    cases hv with
    | byte k =>
      cases mv
      · have hcore : readVar Δ cenv x false = .ok (.scalar (.int .u8 k), cenv) := by
          simp [readVar, hc, Val.isCopy]
        rw [hcore]
        exact Or.inl ⟨_, _, by simp [Slice1Source.read, hs], .byte k, h⟩
      · simp [ExprSim, readVar, hc, Val.isCopy]
    | struct sname =>
      cases mv
      · simp [ExprSim, readVar, hc, struct_not_copy hΔ]
      · have hcore : readVar Δ cenv x true =
            .ok (.struct ⟨sname⟩ [], AList.update cenv x (fun _ => .moved)) := by
          simp [readVar, hc, struct_not_copy hΔ]
        rw [hcore]
        exact Or.inl ⟨_, _, by simp [Slice1Source.read, hs], .struct sname, h.move hx⟩

/-! ### Blocks of Core statements -/

/-- The Core statements of prepared bindings. -/
def coreOf (bs : List LocatedStraightBinding) : List Stmt :=
  bs.map (StraightBinding.toCore ∘ LocatedStraightBinding.statement)

theorem coreOf_append (xs ys : List LocatedStraightBinding) :
    coreOf (xs ++ ys) = coreOf xs ++ coreOf ys := List.map_append

/-- Statements that all execute, in order, from one environment to another. -/
inductive Seq (Δ : Decls) : Env → List Stmt → Env → Prop where
  | nil {env} : Seq Δ env [] env
  | cons {env env₁ env₂ s ss} : execStmt Δ env s = .ok env₁ → Seq Δ env₁ ss env₂ →
      Seq Δ env (s :: ss) env₂

theorem Seq.append {Δ : Decls} {e e₁ e₂ : Env} {xs ys : List Stmt}
    (h₁ : Seq Δ e xs e₁) (h₂ : Seq Δ e₁ ys e₂) : Seq Δ e (xs ++ ys) e₂ := by
  induction h₁ with
  | nil => exact h₂
  | cons hs _ ih => exact .cons hs (ih h₂)

theorem Seq.single {Δ : Decls} {e e₁ : Env} {s : Stmt} (h : execStmt Δ e s = .ok e₁) :
    Seq Δ e [s] e₁ := .cons h .nil

/-- A block that runs leaves the rest of the body to run after it, at the later position. -/
theorem Seq.exec {Δ : Decls} {e e₁ : Env} {xs ys : List Stmt} {r : Terminator} {o : Outcome}
    (h : Seq Δ e xs e₁) : ∀ {position}, Exec Δ (position + xs.length) e₁ ys r o →
      Exec Δ position e (xs ++ ys) r o := by
  induction h with
  | nil => intro position hx; simpa using hx
  | cons hs _ ih =>
    intro position hx
    refine .step hs (ih ?_)
    simpa [Nat.add_assoc, Nat.add_comm 1] using hx

/-- A statement that traps after a block stamps its own position. -/
theorem Seq.trap {Δ : Decls} {e e₁ : Env} {xs ys : List Stmt} {s : Stmt} {r : Terminator} {k : Trap}
    (h : Seq Δ e xs e₁) (ht : execStmt Δ e₁ s = .trap k) (position : Nat) :
    Exec Δ position e (xs ++ s :: ys) r (.done (.trapped k.kind ⟨position + xs.length⟩)) :=
  h.exec (.trap ht)

/-- The source fails with the trap of the statement of `new` that traps first. -/
def TrapIn (Δ : Decls) (cenv : Env) (new : List LocatedStraightBinding)
    (src : Except Slice1Source.Fault (Slice1Source.Value × SEnv)) : Prop :=
  ∃ pre b post env' k, new = pre ++ b :: post ∧ Seq Δ cenv (coreOf pre) env' ∧
    execStmt Δ env' b.statement.toCore = .trap k ∧ src = .error (.trap k b.operationSpan)

theorem TrapIn.append {Δ : Decls} {cenv : Env} {new : List LocatedStraightBinding} {src}
    (h : TrapIn Δ cenv new src) (more : List LocatedStraightBinding) :
    TrapIn Δ cenv (new ++ more) src := by
  obtain ⟨pre, b, post, env', k, rfl, hs, ht, hsrc⟩ := h
  exact ⟨pre, b, post ++ more, env', k, by simp, hs, ht, hsrc⟩

theorem TrapIn.after {Δ : Decls} {cenv env₀ : Env} {pre₀ new : List LocatedStraightBinding} {src}
    (h₀ : Seq Δ cenv (coreOf pre₀) env₀) (h : TrapIn Δ env₀ new src) :
    TrapIn Δ cenv (pre₀ ++ new) src := by
  obtain ⟨pre, b, post, env', k, rfl, hs, ht, hsrc⟩ := h
  exact ⟨pre₀ ++ pre, b, post, env', k, by simp, by rw [coreOf_append]; exact h₀.append hs, ht, hsrc⟩

theorem TrapIn.src {Δ : Decls} {cenv : Env} {new : List LocatedStraightBinding} {src src'}
    (h : TrapIn Δ cenv new src) (hsrc : ∀ f, src = .error f → src' = .error f) : TrapIn Δ cenv new src' := by
  obtain ⟨pre, b, post, env', k, hnew, hs, ht, he⟩ := h
  exact ⟨pre, b, post, env', k, hnew, hs, ht, hsrc _ he⟩

/-- Core bindings outside the scope and below `n` keep their slots. -/
def Frame (scope : Scope) (n : Nat) (cenv cenv' : Env) : Prop :=
  ∀ y : Var, y.id < n → (∀ name, scope.lookup name ≠ some y) → AList.lookup cenv' y = AList.lookup cenv y

theorem Frame.refl (scope : Scope) (n : Nat) (cenv : Env) : Frame scope n cenv cenv :=
  fun _ _ _ => rfl

theorem Frame.trans {scope : Scope} {n : Nat} {e₁ e₂ e₃ : Env}
    (h₁ : Frame scope n e₁ e₂) (h₂ : Frame scope n e₂ e₃) : Frame scope n e₁ e₃ :=
  fun y hy hs => (h₂ y hy hs).trans (h₁ y hy hs)

theorem Frame.mono {scope : Scope} {n m : Nat} {e₁ e₂ : Env} (h : Frame scope n e₁ e₂) (hle : m ≤ n) :
    Frame scope m e₁ e₂ :=
  fun y hy hs => h y (Nat.lt_of_lt_of_le hy hle) hs

theorem Frame.push {scope : Scope} {n : Nat} {e : Env} {t : Var} (sl : Slot) (ht : n ≤ t.id) :
    Frame scope n e ((t, sl) :: e) := by
  intro y hy _
  have hne : t ≠ y := fun h => by rw [← h] at hy; omega
  simp only [AList.lookup_cons, hne, ↓reduceIte]

theorem Frame.update {scope : Scope} {n : Nat} {e : Env} {name : String} {x : Var} (f : Slot → Slot)
    (hx : scope.lookup name = some x) : Frame scope n e (AList.update e x f) := by
  intro y _ hs
  have hne : y ≠ x := fun h => hs name (h ▸ hx)
  simp only [AList.lookup_update, hne, ↓reduceIte]

/-! ### Lowered operands -/

/-- Every variable a lowered operand moves is in scope. -/
def RhsInScope (scope : Scope) : Rhs1 → Prop
  | .move x _ => ∃ name, scope.lookup name = some x
  | _ => True

/-- A copy leaves the environment. -/
theorem readVar_copy_env {Δ : Decls} {env env' : Env} {x : Var} {v : Val}
    (h : readVar Δ env x false = .ok (v, env')) : env' = env := by
  unfold readVar at h
  split at h
  · cases h
  · cases h
  · split at h
    · cases h; rfl
    · cases h

/-- A Slice 0 atom is a literal or a copy: it leaves the environment. -/
theorem evalAtom_slice0_env {Δ : Decls} {env env' : Env} {a : Slice0.Atom} {v : Scalar}
    (h : evalAtom Δ env a.toCore = .ok (v, env')) : env' = env := by
  cases a with
  | lit n => simp only [Slice0.Atom.toCore, evalAtom, R.ok.injEq, Prod.mk.injEq] at h; exact h.2.symm
  | var x =>
    simp only [Slice0.Atom.toCore, evalAtom] at h
    cases hr : readVar Δ env x false with
    | ok p =>
      obtain ⟨v', e'⟩ := p
      rw [hr] at h
      have he := readVar_copy_env hr
      cases v' with
      | scalar sc => simp only [R.ok.injEq, Prod.mk.injEq] at h; rw [← h.2, he]
      | struct _ _ => simp at h
    | trap _ => rw [hr] at h; cases h
    | stuck _ => rw [hr] at h; cases h

/-- Evaluating a lowered operand changes at most the variable it moves. -/
theorem rhs_frame {Δ : Decls} {scope : Scope} {n : Nat} {cenv cenv' : Env} {v : Val} {rhs : Rhs1}
    (hs : RhsInScope scope rhs) (he : evalExpr Δ cenv rhs.expr.toCore = .ok (v, cenv')) :
    Frame scope n cenv cenv' := by
  rcases rhs with (⟨⟨a, _⟩⟩ | ⟨⟨l, _⟩, ⟨r, _⟩, _⟩) | ⟨x, _⟩ | ⟨name, _⟩
  · cases a with
    | lit k =>
      simp only [Rhs1.expr, StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, evalExpr,
        R.ok.injEq, Prod.mk.injEq] at he
      rw [← he.2]; exact Frame.refl _ _ _
    | var x =>
      simp only [Rhs1.expr, StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, evalExpr] at he
      rw [readVar_copy_env he]; exact Frame.refl _ _ _
  · simp only [Rhs1.expr, StraightExpr.toCore, Slice0.Expr.toCore, evalExpr] at he
    cases hl : evalAtom Δ cenv l.toCore with
    | ok pl =>
      obtain ⟨sl, e₁⟩ := pl
      have h₁ := evalAtom_slice0_env hl
      rw [h₁] at hl
      rw [hl] at he
      cases sl with
      | int t a =>
        dsimp only at he
        cases hr : evalAtom Δ cenv r.toCore with
        | ok pr =>
          obtain ⟨sr, e₂⟩ := pr
          have h₂ := evalAtom_slice0_env hr
          rw [h₂] at hr
          rw [hr] at he
          cases sr with
          | int t' b =>
            simp only at he
            split at he
            · split at he
              · simp only [R.ok.injEq, Prod.mk.injEq] at he; rw [← he.2]; exact Frame.refl _ _ _
              · cases he
              · cases he
            · cases he
          | bool _ => cases he
        | trap _ => rw [hr] at he; cases he
        | stuck _ => rw [hr] at he; cases he
      | bool _ => cases he
    | trap _ => rw [hl] at he; cases he
    | stuck _ => rw [hl] at he; cases he
  · obtain ⟨name, hx⟩ := hs
    simp only [Rhs1.expr, StraightExpr.toCore, evalExpr] at he
    unfold readVar at he
    split at he
    · cases he
    · cases he
    · split at he
      · simp only [↓reduceIte, R.ok.injEq, Prod.mk.injEq] at he
        rw [← he.2]; exact Frame.update _ hx
      · cases he
  · simp only [Rhs1.expr, StraightExpr.toCore, evalExpr, evalFields, R.ok.injEq, Prod.mk.injEq] at he
    rw [← he.2]; exact Frame.refl _ _ _

/-! ### Operand steps -/

/-- The binding that materializes an operand as the temporary `t`. -/
def tempBinding (rhs : Rhs1) (t : Nat) : LocatedStraightBinding :=
  ⟨.bind (.name ⟨t⟩) .u8 rhs.expr, rhs.span, rhs.span, rhs.operands, .unnamed none⟩

theorem bindTemp_eq (rhs : Rhs1) (s : State1) :
    (rhs.bindTemp s).1 = ⟨.var ⟨s.next⟩, rhs.span⟩ ∧ (rhs.bindTemp s).2.next = s.next + 1 ∧
      (rhs.bindTemp s).2.bindings.reverse = s.bindings.reverse ++ [tempBinding rhs s.next] := by
  simp [Rhs1.bindTemp, State1.fresh, State1.emit, tempBinding]

/-- A lowered operand after its operand step: a `u8` atom read in the Core environment, with the
source's byte and agreeing environments; or, for an atom read in place, a stuck Core read. -/
def OpSim (Δ : Decls) (scope : Scope) (n : Nat)
    (src : Except Slice1Source.Fault (Slice1Source.Value × SEnv)) (a : Slice0.Atom) (cenv : Env) : Prop :=
  (∃ x senv', evalAtom Δ cenv a.toCore = .ok (.int .u8 x, cenv) ∧ src = .ok (.byte x, senv') ∧
    Inv scope n senv' cenv) ∨
  ∃ w, evalAtom Δ cenv a.toCore = .stuck w

/-- A materialized operand: its temporary is typed `u8`, so it holds the source's byte. -/
theorem temp_sim {Δ : Decls} {ev : Ctx → Expr → Bool} {decls : List String} {scope : Scope}
    {n m : Nat} {src : Except Slice1Source.Fault (Slice1Source.Value × SEnv)} {rhs : Rhs1}
    {cenv : Env} {Γ Γ' : Ctx} {t : Var}
    (hsim : ExprSim decls scope n src (evalExpr Δ cenv rhs.expr.toCore) rhs.span)
    (hin : RhsInScope scope rhs) (hc : Corr Δ Γ cenv)
    (hty : StmtOkWith ev Δ Γ (.let_ (.name t) (.scalar (.int .u8)) rhs.expr.toCore) Γ')
    (hn : n ≤ t.id) (hm : m ≤ t.id) :
    (∃ k, execStmt Δ cenv (.let_ (.name t) (.scalar (.int .u8)) rhs.expr.toCore) = .trap k ∧
        src = .error (.trap k rhs.span)) ∨
    ∃ cenv' x senv', execStmt Δ cenv (.let_ (.name t) (.scalar (.int .u8)) rhs.expr.toCore) = .ok cenv' ∧
      Corr Δ Γ' cenv' ∧ src = .ok (.byte x, senv') ∧ Inv scope n senv' cenv' ∧
      evalAtom Δ cenv' (.copy t) = .ok (.int .u8 x, cenv') ∧ Frame scope m cenv cenv' := by
  cases hty with
  | let_ ht _ hu _ =>
    rcases evalExpr_safe hc ht hu with ⟨k, hk⟩ | ⟨v, env₁, he, hv, _, _⟩
    · rw [hk] at hsim
      exact .inl ⟨k, by simp [execStmt, hk], hsim⟩
    · obtain ⟨cenv', hstep, hc'⟩ : ∃ cenv', execStmt Δ cenv
          (.let_ (.name t) (.scalar (.int .u8)) rhs.expr.toCore) = .ok cenv' ∧ Corr Δ _ cenv' := by
        rcases execStmt_safe hc (.let_ ht ‹_› hu ‹_›) with ⟨k, hk⟩ | ⟨cenv', hs, hc'⟩
        · simp [execStmt, he] at hk
        · exact ⟨cenv', hs, hc'⟩
      have hcenv : cenv' = (t, .val v) :: env₁ := by
        simp [execStmt, he] at hstep; exact hstep.symm
      rw [he] at hsim
      cases hv with
      | scalar hsv =>
        cases hsv with
        | @int _ x hr =>
          rcases hsim with ⟨sv, senv', hsrc, hrel, hinv⟩ | ⟨_, hcv, _⟩
          · cases hrel
            have hinv' : Inv scope n senv' cenv' := by rw [hcenv]; exact hinv.push _ hn
            refine .inr ⟨cenv', x, senv', hstep, hc', hsrc, hinv', ?_, ?_⟩
            · simp [hcenv, evalAtom, readVar, AList.lookup_cons, Val.isCopy]
            · rw [hcenv]; exact (rhs_frame hin he).trans (Frame.push _ hm)
          · cases hcv

/-- An operand read in place: a literal or a local, evaluated again by its consumer. -/
theorem kept_sim {Δ : Decls} {decls : List String} {scope : Scope} {n : Nat}
    {src : Except Slice1Source.Fault (Slice1Source.Value × SEnv)} {a : Slice0.Atom} {span : Surface0.Span}
    {cenv : Env}
    (hsim : ExprSim decls scope n src (evalExpr Δ cenv (Rhs1.scalar (.atom ⟨a, span⟩)).expr.toCore) span) :
    OpSim Δ scope n src a cenv := by
  cases a with
  | lit k =>
    simp only [ExprSim, Rhs1.expr, StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore,
      evalExpr] at hsim
    rcases hsim with ⟨sv, senv', hsrc, hrel, hinv⟩ | ⟨_, hcv, _⟩
    · cases hrel
      exact .inl ⟨k, senv', rfl, hsrc, hinv⟩
    · cases hcv
  | var x =>
    simp only [Rhs1.expr, StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, evalExpr] at hsim
    cases hr : readVar Δ cenv x false with
    | ok p =>
      obtain ⟨cv, e'⟩ := p
      have he := readVar_copy_env hr
      subst he
      rw [hr] at hsim
      rcases hsim with ⟨sv, senv', hsrc, hrel, hinv⟩ | ⟨_, rfl, _, _⟩
      · cases hrel with
        | byte k => exact .inl ⟨k, senv', by simp [Slice0.Atom.toCore, evalAtom, hr], hsrc, hinv⟩
        | struct _ => exact .inr ⟨.typeError, by simp [Slice0.Atom.toCore, evalAtom, hr]⟩
      · exact .inr ⟨.typeError, by simp [Slice0.Atom.toCore, evalAtom, hr]⟩
    | trap k => exact absurd hr (by unfold readVar; split <;> (try split) <;> simp)
    | stuck w => exact .inr ⟨w, by simp [Slice0.Atom.toCore, evalAtom, hr]⟩

/-! ### The source addition -/

theorem src_add_left_error {decls : List String} {senv : SEnv} {l r : Surface1.Expr}
    {site : Surface0.Span} {f : Slice1Source.Fault}
    (h : Slice1Source.evalExpr decls senv l = .error f) :
    Slice1Source.evalExpr decls senv (.add l r site) = .error f := by
  simp [Slice1Source.evalExpr, h, bind, Except.bind]

theorem src_add_left_ok {decls : List String} {senv senv₁ : SEnv} {l r : Surface1.Expr}
    {site : Surface0.Span} {x : Int}
    (h : Slice1Source.evalExpr decls senv l = .ok (.byte x, senv₁)) :
    Slice1Source.evalExpr decls senv (.add l r site) =
      match Slice1Source.evalExpr decls senv₁ r with
      | .ok (.byte y, final) => (Slice1Source.add site x y).map (·, final)
      | .ok _ => .error (.stuck .typeError)
      | .error f => .error f := by
  simp only [Slice1Source.evalExpr, h, bind, Except.bind]
  cases Slice1Source.evalExpr decls senv₁ r with
  | error f => rfl
  | ok p =>
    obtain ⟨v, final⟩ := p
    cases v with
    | byte y =>
      simp only [pure, Except.pure]
      cases Slice1Source.add site x y <;> rfl
    | emptyStruct _ => rfl

/-- The final addition: both operands read as bytes in one environment, then the checked sum,
which traps at the written operator exactly when the source's does. -/
theorem add_sim {Δ : Decls} {decls : List String} {scope : Scope} {m : Nat} {senv : SEnv} {E : Env}
    {left right : Surface1.Expr} {site : Surface0.Span} {la ra : Slice0.Atom}
    (h : (∃ a senv₁, evalAtom Δ E la.toCore = .ok (.int .u8 a, E) ∧
        Slice1Source.evalExpr decls senv left = .ok (.byte a, senv₁) ∧
        OpSim Δ scope m (Slice1Source.evalExpr decls senv₁ right) ra E) ∨
      ∃ w, evalAtom Δ E la.toCore = .stuck w) :
    ExprSim decls scope m (Slice1Source.evalExpr decls senv (.add left right site))
      (evalExpr Δ E (.add la.toCore ra.toCore)) site := by
  rcases h with ⟨a, senv₁, hl, hsl, hr⟩ | ⟨w, hl⟩
  · rw [src_add_left_ok hsl]
    rcases hr with ⟨b, senv₂, hr, hsr, hinv⟩ | ⟨w, hr⟩
    · rw [hsr]
      simp only [evalExpr, hl, hr, ↓reduceIte, Slice1Source.add, checkedAdd]
      cases hb : IntTy.u8.inRange (a + b)
      · simp only [Bool.false_eq_true, ↓reduceIte, ExprSim, Except.map]
      · simp only [↓reduceIte, ExprSim, Except.map]
        exact .inl ⟨_, _, rfl, .byte _, hinv⟩
    · simp [ExprSim, evalExpr, hl, hr]
  · simp [ExprSim, evalExpr, hl]

/-! ### Preparation of an expression -/

theorem asAtom_cases (rhs : Rhs1) (s : State1) :
    rhs.asAtom s = rhs.bindTemp s ∨ ∃ a, rhs = .scalar (.atom a) ∧ rhs.asAtom s = (a, s) := by
  rcases rhs with (⟨a⟩ | ⟨_, _, _⟩) | _ | _
  · exact .inr ⟨a, rfl, rfl⟩
  all_goals exact .inl rfl

theorem expr1_add {scope : Scope} {s s' : State1} {l r : Surface1.Expr} {site : Surface0.Span}
    {rhs : Rhs1} (h : expr1 scope s (.add l r site) = .ok (rhs, s')) :
    ∃ lhs s₁ rr s₃, expr1 scope s l = .ok (lhs, s₁) ∧
      expr1 scope (if r.materialized then lhs.bindTemp s₁ else lhs.asAtom s₁).2 r = .ok (rr, s₃) ∧
      rhs = .scalar (.add (if r.materialized then lhs.bindTemp s₁ else lhs.asAtom s₁).1
        (rr.asAtom s₃).1 site) ∧
      s' = (rr.asAtom s₃).2 := by
  simp only [expr1, bind, Except.bind] at h
  cases hl : expr1 scope s l with
  | error e => rw [hl] at h; cases h
  | ok p =>
    obtain ⟨lhs, s₁⟩ := p
    rw [hl] at h
    dsimp only at h
    cases hr : expr1 scope (if r.materialized then lhs.bindTemp s₁ else lhs.asAtom s₁).2 r with
    | error e => rw [hr] at h; cases h
    | ok q =>
      obtain ⟨rr, s₃⟩ := q
      rw [hr] at h
      simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
      exact ⟨lhs, s₁, rr, s₃, rfl, hr, h.1.symm, h.2.symm⟩

/-- Preparing an expression appends its bindings and advances the fresh variable. -/
theorem expr1_state {scope : Scope} (e : Surface1.Expr) :
    ∀ {s s' : State1} {rhs : Rhs1}, expr1 scope s e = .ok (rhs, s') →
      (∃ new, s'.bindings.reverse = s.bindings.reverse ++ new) ∧ s.next ≤ s'.next := by
  have temp : ∀ (rhs : Rhs1) (s : State1),
      (∃ new, (rhs.bindTemp s).2.bindings.reverse = s.bindings.reverse ++ new) ∧
        s.next ≤ (rhs.bindTemp s).2.next := fun rhs s => by
    obtain ⟨_, h₂, h₃⟩ := bindTemp_eq rhs s
    exact ⟨⟨_, h₃⟩, by omega⟩
  have atom : ∀ (rhs : Rhs1) (s : State1),
      (∃ new, (rhs.asAtom s).2.bindings.reverse = s.bindings.reverse ++ new) ∧
        s.next ≤ (rhs.asAtom s).2.next := fun rhs s => by
    rcases asAtom_cases rhs s with h | ⟨a, _, h⟩
    · rw [h]; exact temp rhs s
    · rw [h]; exact ⟨⟨[], by simp⟩, Nat.le_refl _⟩
  have trans : ∀ {s₁ s₂ s₃ : State1},
      ((∃ new, s₂.bindings.reverse = s₁.bindings.reverse ++ new) ∧ s₁.next ≤ s₂.next) →
      ((∃ new, s₃.bindings.reverse = s₂.bindings.reverse ++ new) ∧ s₂.next ≤ s₃.next) →
      (∃ new, s₃.bindings.reverse = s₁.bindings.reverse ++ new) ∧ s₁.next ≤ s₃.next :=
    fun ⟨⟨n₁, h₁⟩, l₁⟩ ⟨⟨n₂, h₂⟩, l₂⟩ => ⟨⟨n₁ ++ n₂, by rw [h₂, h₁, List.append_assoc]⟩, by omega⟩
  induction e with
  | integer n suffix span =>
    intro s s' rhs h
    simp only [expr1] at h
    split at h
    · cases h
    · cases h; exact ⟨⟨[], by simp⟩, Nat.le_refl _⟩
  | «local» name span =>
    intro s s' rhs h
    simp only [expr1] at h
    split at h
    · cases h; exact ⟨⟨[], by simp⟩, Nat.le_refl _⟩
    · cases h
  | move name _ span =>
    intro s s' rhs h
    simp only [expr1] at h
    split at h
    · cases h; exact ⟨⟨[], by simp⟩, Nat.le_refl _⟩
    · cases h
  | construct name _ extent =>
    intro s s' rhs h
    simp only [expr1] at h
    cases h; exact ⟨⟨[], by simp⟩, Nat.le_refl _⟩
  | add l r site ihl ihr =>
    intro s s' rhs h
    obtain ⟨lhs, s₁, rr, s₃, hl, hr, _, rfl⟩ := expr1_add h
    have hmid : (∃ new, (if r.materialized then lhs.bindTemp s₁ else lhs.asAtom s₁).2.bindings.reverse =
        s₁.bindings.reverse ++ new) ∧ s₁.next ≤ (if r.materialized then lhs.bindTemp s₁ else lhs.asAtom s₁).2.next := by
      split
      · exact temp lhs s₁
      · exact atom lhs s₁
    exact trans (trans (ihl hl) hmid) (trans (ihr hr) (atom rr s₃))

theorem expr1_materialized {scope : Scope} {s s' : State1} {e : Surface1.Expr} {rhs : Rhs1}
    (hmat : e.materialized = true) (h : expr1 scope s e = .ok (rhs, s')) (s₀ : State1) :
    rhs.asAtom s₀ = rhs.bindTemp s₀ := by
  cases e with
  | integer => simp [Surface1.Expr.materialized] at hmat
  | «local» => simp [Surface1.Expr.materialized] at hmat
  | move name _ span =>
    simp only [expr1] at h
    split at h
    · cases h; rfl
    · cases h
  | construct => simp only [expr1] at h; cases h; rfl
  | add l r site => obtain ⟨_, _, _, _, _, _, rfl, rfl⟩ := expr1_add h; rfl

theorem expr1_plain {scope : Scope} {s s' : State1} {e : Surface1.Expr} {rhs : Rhs1}
    (hmat : e.materialized = false) (h : expr1 scope s e = .ok (rhs, s')) :
    s' = s ∧ ∃ a, rhs = .scalar (.atom a) := by
  cases e with
  | integer =>
    simp only [expr1] at h
    split at h
    · cases h
    · cases h; exact ⟨rfl, _, rfl⟩
  | «local» =>
    simp only [expr1] at h
    split at h
    · cases h; exact ⟨rfl, _, rfl⟩
    · cases h
  | _ => simp [Surface1.Expr.materialized] at hmat

theorem body_uncons {ev : Ctx → Expr → Bool} {Δ : Decls} {Γ : Ctx} {s : Stmt} {ss : List Stmt}
    {r : Terminator} (h : BodyOkWith ev Δ Γ (s :: ss) r) :
    ∃ Γ₁, StmtOkWith ev Δ Γ s Γ₁ ∧ BodyOkWith ev Δ Γ₁ ss r := by
  cases h with
  | cons hs hb => exact ⟨_, hs, hb⟩

theorem TrapIn.nil {Δ : Decls} {cenv : Env} {src} (h : TrapIn Δ cenv [] src) : False := by
  obtain ⟨pre, b, post, _, _, hnew, _⟩ := h
  simp at hnew

theorem coreOf_split (a : List LocatedStraightBinding) (b : LocatedStraightBinding)
    (c : List LocatedStraightBinding) (rest : List Stmt) :
    coreOf (a ++ b :: c) ++ rest = coreOf a ++ (b.statement.toCore :: (coreOf c ++ rest)) := by
  simp [coreOf]

theorem coreOf_snoc (a : List LocatedStraightBinding) (b : LocatedStraightBinding) (rest : List Stmt) :
    coreOf (a ++ [b]) ++ rest = coreOf a ++ (b.statement.toCore :: rest) := by
  simp [coreOf]

theorem coreOf_cons (b : LocatedStraightBinding) (bs : List LocatedStraightBinding) :
    coreOf (b :: bs) = b.statement.toCore :: coreOf bs := rfl

/-- A copy of a variable whose slot is kept reads the same value. -/
theorem copy_kept {Δ : Decls} {E E' : Env} {x : Var} {v : Scalar}
    (hl : AList.lookup E' x = AList.lookup E x) (h : evalAtom Δ E (.copy x) = .ok (v, E)) :
    evalAtom Δ E' (.copy x) = .ok (v, E') := by
  simp only [evalAtom, readVar, hl] at h ⊢
  cases hx : AList.lookup E x with
  | none => simp [hx] at h
  | some sl =>
    cases sl with
    | moved => simp [hx] at h
    | val w =>
      simp only [hx] at h ⊢
      cases hw : w.isCopy Δ == !false
      · simp_all
      · cases w with
        | scalar sc => simp_all
        | struct _ _ => simp_all

/-- Preparing an expression and running its bindings simulates the source evaluation of the
expression: the first trapping binding traps as the source does, at the same written operation;
otherwise the bindings run, keep every Core binding outside the scope, and leave the pending
operand to simulate the source value. -/
theorem expr_sim {Δ : Decls} (hΔ : Linear Δ) {ev : Ctx → Expr → Bool} (decls : List String)
    (scope : Scope) (m : Nat) (e : Surface1.Expr) :
    ∀ {s s' : State1} {rhs : Rhs1} {senv : SEnv} {cenv : Env} {Γ : Ctx}
      {new : List LocatedStraightBinding} {rest : List Stmt} {ret : Terminator},
      expr1 scope s e = .ok (rhs, s') → s'.bindings.reverse = s.bindings.reverse ++ new →
      m ≤ s.next → Inv scope m senv cenv → Corr Δ Γ cenv → BodyOkWith ev Δ Γ (coreOf new ++ rest) ret →
      TrapIn Δ cenv new (Slice1Source.evalExpr decls senv e) ∨
      ∃ cenv₁ Γ₁, Seq Δ cenv (coreOf new) cenv₁ ∧ Corr Δ Γ₁ cenv₁ ∧ BodyOkWith ev Δ Γ₁ rest ret ∧
        Frame scope s.next cenv cenv₁ ∧ RhsInScope scope rhs ∧
        ExprSim decls scope m (Slice1Source.evalExpr decls senv e) (evalExpr Δ cenv₁ rhs.expr.toCore)
          rhs.span := by
  induction e with
  | integer n suffix span =>
    intro s s' rhs senv cenv Γ new rest ret hexp hnew _ hinv hc hb
    simp only [expr1] at hexp
    split at hexp
    · cases hexp
    · rename_i hsuf
      cases hexp
      have hn : new = [] := by simpa using hnew
      subst hn
      refine .inr ⟨cenv, Γ, .nil, hc, hb, Frame.refl _ _ _, trivial, ?_⟩
      have hs : suffix = none := by simpa [Core.Slice0Rules.ExpectedTypeLiteral] using hsuf
      subst hs
      simp only [Rhs1.expr, StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore,
        evalExpr, ExprSim, Slice1Source.evalExpr, Option.isNone_none, ↓reduceIte]
      exact .inl ⟨_, _, rfl, .byte _, hinv⟩
  | «local» name span =>
    intro s s' rhs senv cenv Γ new rest ret hexp hnew _ hinv hc hb
    simp only [expr1] at hexp
    split at hexp
    · rename_i x hx
      cases hexp
      have hn : new = [] := by simpa using hnew
      subst hn
      exact .inr ⟨cenv, Γ, .nil, hc, hb, Frame.refl _ _ _, trivial, read_sim hΔ decls hinv hx false _⟩
    · cases hexp
  | move name _ nameSpan =>
    intro s s' rhs senv cenv Γ new rest ret hexp hnew _ hinv hc hb
    simp only [expr1] at hexp
    split at hexp
    · rename_i x hx
      cases hexp
      have hn : new = [] := by simpa using hnew
      subst hn
      exact .inr ⟨cenv, Γ, .nil, hc, hb, Frame.refl _ _ _, ⟨name, hx⟩, read_sim hΔ decls hinv hx true _⟩
    · cases hexp
  | construct name _ extent =>
    intro s s' rhs senv cenv Γ new rest ret hexp hnew _ hinv hc hb
    simp only [expr1] at hexp
    cases hexp
    have hn : new = [] := by simpa using hnew
    subst hn
    refine .inr ⟨cenv, Γ, .nil, hc, hb, Frame.refl _ _ _, trivial, ?_⟩
    simp only [Rhs1.expr, StraightExpr.toCore, evalExpr, evalFields, ExprSim, Slice1Source.evalExpr]
    cases hd : decls.contains name
    · exact .inr ⟨name, rfl, hd, by simp⟩
    · exact .inl ⟨_, _, by simp, .struct name, hinv⟩
  | add l r site ihl ihr =>
    intro s s' rhs senv cenv Γ new rest ret hexp hnew hm hinv hc hb
    obtain ⟨lhs, s₁, rr, s₃, hl, hr, rfl, rfl⟩ := expr1_add hexp
    obtain ⟨⟨new_l, hnl⟩, hle₁⟩ := expr1_state l hl
    cases hmat : r.materialized with
    | true =>
      simp only [hmat, ↓reduceIte] at hr hnew ⊢
      rw [expr1_materialized hmat hr] at hnew ⊢
      obtain ⟨⟨new_r, hnr⟩, hle₃⟩ := expr1_state r hr
      obtain ⟨hl1, hl2, hl3⟩ := bindTemp_eq lhs s₁
      obtain ⟨hr1, hr2, hr3⟩ := bindTemp_eq rr s₃
      rw [hl1, hr1]
      rw [hr3, hnr, hl3, hnl] at hnew
      simp only [List.append_assoc, List.cons_append, List.nil_append] at hnew
      have hnew' := List.append_cancel_left hnew
      subst hnew'
      rw [coreOf_split, coreOf_snoc] at hb
      rcases ihl hl hnl hm hinv hc hb with htrap | ⟨cenv₁, Γ₁, hseq₁, hc₁, hb₁, hfr₁, hin₁, hsim₁⟩
      · exact .inl ((htrap.append _).src fun f hf => src_add_left_error hf)
      obtain ⟨Γ₁', hst₁, hb₁'⟩ := body_uncons hb₁
      rcases temp_sim hsim₁ hin₁ hc₁ hst₁ (by omega : m ≤ s₁.next) (by omega : s.next ≤ s₁.next) with
        ⟨k, hk, hsrc⟩ | ⟨cenv₂, a, senv₁, hstep₂, hc₂, hsrcl, hinv₂, hev₂, hfr₂⟩
      · exact .inl ⟨new_l, _, _, cenv₁, k, rfl, hseq₁, hk, src_add_left_error hsrc⟩
      have hle₂ : m ≤ (lhs.bindTemp s₁).2.next := by rw [hl2]; omega
      rcases ihr hr hnr hle₂ hinv₂ hc₂ hb₁' with htrap | ⟨cenv₃, Γ₃, hseq₃, hc₃, hb₃, hfr₃, hin₃, hsim₃⟩
      · have hpre : Seq Δ cenv (coreOf (new_l ++ [tempBinding lhs s₁.next])) cenv₂ := by
          rw [coreOf_append]; exact hseq₁.append (.single hstep₂)
        have h := (TrapIn.after hpre htrap).append [tempBinding rr s₃.next]
        simp only [List.append_assoc, List.cons_append, List.nil_append] at h
        exact .inl (h.src fun f hf => by rw [src_add_left_ok hsrcl, hf])
      obtain ⟨Γ₃', hst₃, hb₃'⟩ := body_uncons hb₃
      rcases temp_sim hsim₃ hin₃ hc₃ hst₃ (by omega : m ≤ s₃.next)
          (by omega : (lhs.bindTemp s₁).2.next ≤ s₃.next) with
        ⟨k, hk, hsrc⟩ | ⟨cenv₄, b, senv₂, hstep₄, hc₄, hsrcr, hinv₄, hev₄, hfr₄⟩
      · refine .inl ⟨new_l ++ tempBinding lhs s₁.next :: new_r, tempBinding rr s₃.next, [], cenv₃, k,
          by simp, ?_, hk, ?_⟩
        · rw [coreOf_append, coreOf_cons]; exact hseq₁.append (.cons hstep₂ hseq₃)
        · rw [src_add_left_ok hsrcl, hsrc]; rfl
      have hkeep : Frame scope (lhs.bindTemp s₁).2.next cenv₂ cenv₄ := hfr₃.trans hfr₄
      have hlt : (⟨s₁.next⟩ : Var).id < (lhs.bindTemp s₁).2.next := by rw [hl2]; exact Nat.lt_succ_self _
      have hout : ∀ name, scope.lookup name ≠ some ⟨s₁.next⟩ := fun name h => by
        have := hinv.lt name _ h; simp only at this; omega
      refine .inr ⟨cenv₄, Γ₃', ?_, hc₄, hb₃', ?_, trivial,
        add_sim (.inl ⟨a, senv₁, copy_kept (hkeep _ hlt hout) hev₂, hsrcl,
          .inl ⟨b, senv₂, hev₄, hsrcr, hinv₄⟩⟩)⟩
      · rw [coreOf_append, coreOf_cons, coreOf_append]
        exact hseq₁.append (.cons hstep₂ (hseq₃.append (.single hstep₄)))
      · exact hfr₁.trans (hfr₂.trans (hkeep.mono (by rw [hl2]; omega)))
    | false =>
      simp only [hmat, Bool.false_eq_true, ↓reduceIte] at hr hnew ⊢
      obtain ⟨rfl, ra, rfl⟩ := expr1_plain hmat hr
      clear hexp
      rcases asAtom_cases lhs s₁ with hla | ⟨la, rfl, hla⟩
      · rw [hla] at hr hnew ⊢
        simp only [Rhs1.asAtom] at hnew ⊢
        obtain ⟨hl1, hl2, hl3⟩ := bindTemp_eq lhs s₁
        rw [hl1]
        rw [hl3, hnl] at hnew
        simp only [List.append_assoc] at hnew
        have hnew' := List.append_cancel_left hnew
        subst hnew'
        rw [coreOf_snoc] at hb
        rcases ihl hl hnl hm hinv hc hb with htrap | ⟨cenv₁, Γ₁, hseq₁, hc₁, hb₁, hfr₁, hin₁, hsim₁⟩
        · exact .inl ((htrap.append _).src fun f hf => src_add_left_error hf)
        obtain ⟨Γ₁', hst₁, hb₁'⟩ := body_uncons hb₁
        rcases temp_sim hsim₁ hin₁ hc₁ hst₁ (by omega : m ≤ s₁.next) (by omega : s.next ≤ s₁.next) with
          ⟨k, hk, hsrc⟩ | ⟨cenv₂, a, senv₁, hstep₂, hc₂, hsrcl, hinv₂, hev₂, hfr₂⟩
        · exact .inl ⟨new_l, _, [], cenv₁, k, rfl, hseq₁, hk, src_add_left_error hsrc⟩
        have hle₂ : m ≤ (lhs.bindTemp s₁).2.next := by rw [hl2]; omega
        rcases ihr (new := []) hr (by simp) hle₂ hinv₂ hc₂ hb₁' with htrap |
            ⟨cenv₃, Γ₃, hseq₃, hc₃, hb₃, _, _, hsim₃⟩
        · exact absurd htrap TrapIn.nil
        cases hseq₃
        refine .inr ⟨cenv₂, Γ₃, ?_, hc₃, hb₃, hfr₁.trans hfr₂, trivial,
          add_sim (.inl ⟨a, senv₁, hev₂, hsrcl, kept_sim hsim₃⟩)⟩
        rw [coreOf_append]; exact hseq₁.append (.single hstep₂)
      · rw [hla] at hr hnew ⊢
        simp only [Rhs1.asAtom] at hnew ⊢
        rw [hnl] at hnew
        have hnew' := List.append_cancel_left hnew
        subst hnew'
        rcases ihl hl hnl hm hinv hc hb with htrap | ⟨cenv₁, Γ₁, hseq₁, hc₁, hb₁, hfr₁, _, hsim₁⟩
        · exact .inl (htrap.src fun f hf => src_add_left_error hf)
        rcases kept_sim hsim₁ with ⟨a, senv₁, hev, hsrcl, hinv₁⟩ | ⟨w, hst⟩
        · rcases ihr (new := []) hr (by simp) (show m ≤ s₁.next by omega) hinv₁ hc₁ (by simpa [coreOf] using hb₁) with htrap |
              ⟨cenv₃, Γ₃, hseq₃, hc₃, hb₃, _, _, hsim₃⟩
          · exact absurd htrap TrapIn.nil
          cases hseq₃
          exact .inr ⟨cenv₁, Γ₃, hseq₁, hc₃, hb₃, hfr₁, trivial,
            add_sim (.inl ⟨a, senv₁, hev, hsrcl, kept_sim hsim₃⟩)⟩
        · exact .inr ⟨cenv₁, Γ₁, hseq₁, hc₁, hb₁, hfr₁, trivial, add_sim (.inr ⟨w, hst⟩)⟩

end ConcreteSpec.Proofs.Surface1Execution
