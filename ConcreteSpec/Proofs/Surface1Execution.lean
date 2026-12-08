import ConcreteSpec.Admission.Types
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.NameTrie
import ConcreteSpec.Spec.Outcome
import ConcreteSpec.Spec.Slice0Rules
import ConcreteSpec.Spec.Slice0Syntax
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Statics
import ConcreteSpec.Spec.Surface0
import ConcreteSpec.Spec.Transition
import ConcreteSpec.Surface1
import ConcreteSpec.Proofs.Basics
import ConcreteSpec.Proofs.Slice1
import ConcreteSpec.Proofs.Surface1Preparation
import ConcreteSpec.Spec.Slice1SourceSemantics
import ConcreteSpec.StageInterface
import ConcreteSpec.Surface1Elaboration

/-! # Slice 1 source and Core execution agree

The source evaluator (`Slice1Source.run`) runs the written program by name. Core runs the program
that `prepareSurface1` prepares from it, where names are resolved to variables, operands are
materialized into temporaries and every failure is stamped at its statement's position. On a
prepared program that Core types (on either arithmetic route), both reach a terminal and the
terminals agree before projection: the same exit code, or the same trap kind with the Core site
resolving, through the prepared trap sites, to the source's written span (`execution_agrees`).

The simulation relates the two environments through the preparation scope (`Inv`): each written
name in scope and its variable hold related values, or are both moved. Core typing is used for
what the source checks dynamically and Core does not: a `let` annotation, and a constructor's
declaration. Everything else, including every stuck state, is matched or excluded by Core safety
(`runBody_safe`). -/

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
  ⟨.bind (.name ⟨t⟩) .u8 rhs.expr, rhs.span, rhs.span, rhs.operands, .unnamed none,
    rhs.constructorSpan⟩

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
  rw [expr1_equation] at h
  simp only [bind, Except.bind] at h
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
    simp only [expr1_equation] at h
    split at h
    · cases h
    · cases h; exact ⟨⟨[], by simp⟩, Nat.le_refl _⟩
  | «local» name span =>
    intro s s' rhs h
    simp only [expr1_equation] at h
    split at h
    · cases h; exact ⟨⟨[], by simp⟩, Nat.le_refl _⟩
    · cases h
  | move name _ span =>
    intro s s' rhs h
    simp only [expr1_equation] at h
    split at h
    · cases h; exact ⟨⟨[], by simp⟩, Nat.le_refl _⟩
    · cases h
  | construct name _ extent =>
    intro s s' rhs h
    simp only [expr1_equation] at h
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
    simp only [expr1_equation] at h
    split at h
    · cases h; rfl
    · cases h
  | construct => simp only [expr1_equation] at h; cases h; rfl
  | add l r site => obtain ⟨_, _, _, _, _, _, rfl, rfl⟩ := expr1_add h; rfl

theorem expr1_plain {scope : Scope} {s s' : State1} {e : Surface1.Expr} {rhs : Rhs1}
    (hmat : e.materialized = false) (h : expr1 scope s e = .ok (rhs, s')) :
    s' = s ∧ ∃ a, rhs = .scalar (.atom a) := by
  cases e with
  | integer =>
    simp only [expr1_equation] at h
    split at h
    · cases h
    · cases h; exact ⟨rfl, _, rfl⟩
  | «local» =>
    simp only [expr1_equation] at h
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
    simp only [expr1_equation] at hexp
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
    simp only [expr1_equation] at hexp
    split at hexp
    · rename_i x hx
      cases hexp
      have hn : new = [] := by simpa using hnew
      subst hn
      exact .inr ⟨cenv, Γ, .nil, hc, hb, Frame.refl _ _ _, trivial, read_sim hΔ decls hinv hx false _⟩
    · cases hexp
  | move name _ nameSpan =>
    intro s s' rhs senv cenv Γ new rest ret hexp hnew _ hinv hc hb
    simp only [expr1_equation] at hexp
    split at hexp
    · rename_i x hx
      cases hexp
      have hn : new = [] := by simpa using hnew
      subst hn
      exact .inr ⟨cenv, Γ, .nil, hc, hb, Frame.refl _ _ _, ⟨name, hx⟩, read_sim hΔ decls hinv hx true _⟩
    · cases hexp
  | construct name _ extent =>
    intro s s' rhs senv cenv Γ new rest ret hexp hnew _ hinv hc hb
    simp only [expr1_equation] at hexp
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

/-! ### Preparation of a body -/

section Body
variable {decls : List String} {declarations : List (Name × Surface0.Span)} {context : CoreContext}
  {closeBrace : Surface0.Span}

theorem body1_typed {scope : Scope} {s : State1} {name : String} {ty : Ty} {tySpan : Surface0.Span}
    {rhs : Surface1.Expr} {nameSpan rs sp : Surface0.Span} {rest : List Surface1.Statement}
    {p : StraightProgram}
    (h : body1 decls declarations context closeBrace scope s
      (.bind name (.typed ty tySpan) rhs nameSpan rs sp :: rest) = .ok p) :
    ∃ bound ty' rhs' s₁, binder decls scope name nameSpan = .ok bound ∧
      annotation decls context s.bindings.length tySpan ty = .ok ty' ∧
      expr1 scope s rhs = .ok (rhs', s₁) ∧
      ((bound = none ∧ body1 decls declarations context closeBrace scope
          (s₁.emit (.bind .wild ty' rhs'.expr) rhs'.span nameSpan rhs'.operands (.unnamed none)
            rhs'.constructorSpan) rest = .ok p) ∨
        ∃ written, bound = some written ∧ body1 decls declarations context closeBrace
          ((written, ⟨s₁.next⟩) :: scope)
          ({ s₁ with next := s₁.next + 1 }.emit (.bind (.name ⟨s₁.next⟩) ty' rhs'.expr) rhs'.span nameSpan
            rhs'.operands (.named ⟨written⟩) rhs'.constructorSpan) rest = .ok p) := by
  simp only [body1, body1Using, expr1Using_list, binderUsing_list, annotationUsing_list, State1.emitted_eq, bind, Except.bind] at h
  cases hb : binder decls scope name nameSpan with
  | error e => rw [hb] at h; cases h
  | ok bound =>
    rw [hb] at h
    cases ha : annotation decls context s.bindings.length tySpan ty with
    | error e => rw [ha] at h; cases h
    | ok ty' =>
      rw [ha] at h
      cases he : expr1 scope s rhs with
      | error e => rw [he] at h; cases h
      | ok q =>
        obtain ⟨rhs', s₁⟩ := q
        rw [he] at h
        refine ⟨bound, ty', rhs', s₁, rfl, rfl, rfl, ?_⟩
        cases bound with
        | none => exact .inl ⟨rfl, h⟩
        | some written => exact .inr ⟨written, rfl, h⟩

theorem body1_destructure {scope : Scope} {s : State1} {name : String} {close : Surface0.Span}
    {rhs : Surface1.Expr} {nameSpan rs sp : Surface0.Span} {rest : List Surface1.Statement}
    {p : StraightProgram}
    (h : body1 decls declarations context closeBrace scope s
      (.bind name (.destructure close) rhs nameSpan rs sp :: rest) = .ok p) :
    name ∈ decls ∧ ∃ rhs' s₁, expr1 scope s rhs = .ok (rhs', s₁) ∧
      body1 decls declarations context closeBrace scope
        (s₁.emit (.destructure ⟨name⟩ rhs'.expr) rhs'.span nameSpan rhs'.operands (.unnamed none)
            rhs'.constructorSpan) rest = .ok p := by
  simp only [body1, body1Using, expr1Using_list, decide_eq_true_eq, bind, Except.bind] at h
  by_cases hd : name ∈ decls
  · simp only [hd, ↓reduceIte] at h
    cases he : expr1 scope s rhs with
    | error e => rw [he] at h; cases h
    | ok q =>
      obtain ⟨rhs', s₁⟩ := q
      rw [he] at h
      exact ⟨hd, rhs', s₁, rfl, h⟩
  · simp only [hd, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at h
    cases h

theorem body1_ret {scope : Scope} {s : State1} {value : Surface1.Expr} {operand sp : Surface0.Span}
    {rest : List Surface1.Statement} {p : StraightProgram}
    (h : body1 decls declarations context closeBrace scope s (.ret value operand sp :: rest) = .ok p) :
    ∃ rhs' s₁, expr1 scope s value = .ok (rhs', s₁) ∧ rest = [] ∧
      p = ⟨declarations, (rhs'.asAtom s₁).2.bindings.reverse,
        .ret (rhs'.asAtom s₁).1.atom (rhs'.asAtom s₁).1.span, sp⟩ := by
  simp only [body1, body1Using, expr1Using_list, reverseRows_result, List.append_nil, bind, Except.bind] at h
  cases he : expr1 scope s value with
  | error e => rw [he] at h; cases h
  | ok q =>
    obtain ⟨rhs', s₁⟩ := q
    rw [he] at h
    cases rest with
    | nil =>
      simp only [pure, Except.pure, Except.ok.injEq] at h
      exact ⟨rhs', s₁, rfl, rfl, h.symm⟩
    | cons next _ => cases h

theorem body1_call {scope : Scope} {s : State1} {name : String} {site sp : Surface0.Span}
    {rest : List Surface1.Statement} {p : StraightProgram}
    (h : body1 decls declarations context closeBrace scope s (.call name site sp :: rest) = .ok p) :
    name = "abort" ∧ rest = [] ∧ p = ⟨declarations, s.bindings.reverse, .abort, site⟩ := by
  simp only [body1, body1Using, reverseRows_result, List.append_nil, bind, Except.bind] at h
  by_cases hn : name = "abort"
  · simp only [hn, ↓reduceIte, pure, Except.pure] at h
    cases rest with
    | nil =>
      simp only [Except.ok.injEq] at h
      exact ⟨hn, rfl, h.symm⟩
    | cons next _ => cases h
  · simp only [hn, ↓reduceIte, throw, throwThe, MonadExceptOf.throw] at h
    cases h

theorem asAtom_state (rhs : Rhs1) (s : State1) :
    ∃ new, (rhs.asAtom s).2.bindings.reverse = s.bindings.reverse ++ new := by
  rcases asAtom_cases rhs s with h | ⟨a, _, h⟩
  · rw [h]; exact ⟨_, (bindTemp_eq rhs s).2.2⟩
  · rw [h]; exact ⟨[], by simp⟩

/-- A prepared body keeps the declarations and appends to the bindings already emitted. -/
theorem body1_shape (stmts : List Surface1.Statement) :
    ∀ {scope : Scope} {s : State1} {p : StraightProgram},
      body1 decls declarations context closeBrace scope s stmts = .ok p →
      p.declarations = declarations ∧ ∃ new, p.bindings = s.bindings.reverse ++ new := by
  induction stmts with
  | nil => intro scope s p h; simp [body1, body1Using, throw, throwThe, MonadExceptOf.throw] at h
  | cons stmt rest ih =>
    intro scope s p h
    cases stmt with
    | bind name tail rhs nameSpan rs sp =>
      cases tail with
      | typed ty tySpan =>
        obtain ⟨bound, ty', rhs', s₁, _, _, he, hk⟩ := body1_typed h
        obtain ⟨⟨new₁, h₁⟩, _⟩ := expr1_state rhs he
        rcases hk with ⟨_, hk⟩ | ⟨written, _, hk⟩
        · obtain ⟨hd, new₂, h₂⟩ := ih hk
          refine ⟨hd, new₁ ++
            ⟨.bind .wild ty' rhs'.expr, rhs'.span, nameSpan, rhs'.operands, .unnamed none,
            rhs'.constructorSpan⟩ :: new₂, ?_⟩
          rw [h₂]; simp [State1.emit, h₁]
        · obtain ⟨hd, new₂, h₂⟩ := ih hk
          refine ⟨hd, new₁ ++ ⟨.bind (.name ⟨s₁.next⟩) ty' rhs'.expr, rhs'.span, nameSpan, rhs'.operands,
            .named ⟨written⟩, rhs'.constructorSpan⟩ :: new₂, ?_⟩
          rw [h₂]; simp [State1.emit, h₁]
      | destructure close =>
        obtain ⟨_, rhs', s₁, he, hk⟩ := body1_destructure h
        obtain ⟨⟨new₁, h₁⟩, _⟩ := expr1_state rhs he
        obtain ⟨hd, new₂, h₂⟩ := ih hk
        refine ⟨hd, new₁ ++
          ⟨.destructure ⟨name⟩ rhs'.expr, rhs'.span, nameSpan, rhs'.operands, .unnamed none,
            rhs'.constructorSpan⟩ :: new₂, ?_⟩
        rw [h₂]; simp [State1.emit, h₁]
    | ret value operand sp =>
      obtain ⟨rhs', s₁, he, _, rfl⟩ := body1_ret h
      obtain ⟨⟨new₁, h₁⟩, _⟩ := expr1_state value he
      obtain ⟨new₂, h₂⟩ := asAtom_state rhs' s₁
      exact ⟨rfl, new₁ ++ new₂, by simp only [h₂, h₁, List.append_assoc]⟩
    | call name site sp =>
      obtain ⟨_, _, rfl⟩ := body1_call h
      exact ⟨rfl, [], by simp⟩

end Body

/-! ### Trap sites -/

theorem readVar_ne_trap {Δ : Decls} {env : Env} {x : Var} {mv : Bool} {k : Trap} :
    readVar Δ env x mv ≠ .trap k := by
  unfold readVar
  split
  · simp
  · simp
  · split <;> simp

/-- Only an addition traps. -/
theorem straight_trap {Δ : Decls} {env : Env} {r : StraightExpr} {k : Trap}
    (h : evalExpr Δ env r.toCore = .trap k) : (StraightBinding.bind .wild .u8 r).traps = true := by
  rcases r with (a | ⟨_, _⟩) | x | name
  · cases a with
    | lit n => simp [StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, evalExpr] at h
    | var x =>
      simp only [StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, evalExpr] at h
      exact absurd h readVar_ne_trap
  · rfl
  · simp only [StraightExpr.toCore, evalExpr] at h
    exact absurd h readVar_ne_trap
  · simp [StraightExpr.toCore, evalExpr, evalFields] at h

theorem let_trap {Δ : Decls} {env : Env} {bd : Binder} {t : Ty} {e : Expr} {k : Trap}
    (h : execStmt Δ env (.let_ bd t e) = .trap k) : evalExpr Δ env e = .trap k := by
  cases bd <;>
  · simp only [execStmt] at h
    cases he : evalExpr Δ env e with
    | ok q => rw [he] at h; cases h
    | trap k' => rw [he] at h
    | stuck w => rw [he] at h; cases h

theorem letStruct_trap {Δ : Decls} {env : Env} {s : Name} {e : Expr} {k : Trap}
    (h : execStmt Δ env (.letStruct s [] e) = .trap k) : evalExpr Δ env e = .trap k := by
  simp only [execStmt] at h
  cases he : evalExpr Δ env e with
  | ok q =>
    obtain ⟨v, env₁⟩ := q
    rw [he] at h
    cases v with
    | scalar _ => cases h
    | struct s' vs =>
      dsimp only at h
      split at h
      · simp [destructure] at h
      · cases h
  | trap k' => rw [he] at h
  | stuck w => rw [he] at h; cases h

/-- A binding that traps is an addition, so it has a trap site. -/
theorem trap_traps {Δ : Decls} {env : Env} {b : StraightBinding} {k : Trap}
    (h : execStmt Δ env b.toCore = .trap k) : b.traps = true := by
  cases b with
  | slice0 st =>
    have := straight_trap (r := .scalar st.e) (let_trap h)
    exact this
  | bind bd ty rhs => exact straight_trap (let_trap h)
  | destructure name rhs => exact straight_trap (letStruct_trap h)

theorem bindingSites_bounds (n : Nat) (bs : List LocatedStraightBinding) :
    ∀ q ∈ StraightProgram.bindingSites n bs, n ≤ q.1 ∧ q.1 < n + bs.length := by
  induction bs generalizing n with
  | nil => simp [StraightProgram.bindingSites]
  | cons b rest ih =>
    intro q hq
    simp only [StraightProgram.bindingSites, List.mem_append] at hq
    rcases hq with hq | hq
    · split at hq
      · simp only [List.mem_singleton] at hq
        subst hq
        simp only [List.length_cons]
        exact ⟨Nat.le_refl _, by omega⟩
      · cases hq
    · have := ih (n + 1) q hq
      simp only [List.length_cons]
      exact ⟨by omega, by omega⟩

theorem lookup_append_skip {β : Type} (xs ys : List (Nat × β)) (k : Nat) (hx : ∀ q ∈ xs, q.1 ≠ k) :
    (xs ++ ys).lookup k = ys.lookup k := by
  induction xs with
  | nil => rfl
  | cons q rest ih =>
    obtain ⟨a, b⟩ := q
    have hne : (k == a) = false := by
      have := hx (a, b) (by simp)
      simp only [beq_eq_false_iff_ne]
      exact fun h => this h.symm
    simp only [List.cons_append, List.lookup, hne]
    exact ih fun q hq => hx q (by simp [hq])

/-- A trapping binding's position resolves to its written operation. -/
theorem trapSites_binding {p : StraightProgram} {pre post : List LocatedStraightBinding}
    {b : LocatedStraightBinding} (hp : p.bindings = pre ++ b :: post) (ht : b.statement.traps = true) :
    p.trapSites.lookup pre.length = some b.operationSpan := by
  unfold StraightProgram.trapSites
  rw [hp, Surface1Preparation.bindingSites_append, List.append_assoc,
    lookup_append_skip _ _ _ fun q hq => by have := bindingSites_bounds 0 pre q hq; omega]
  simp [StraightProgram.bindingSites, ht]

/-- An abort's position resolves to its written call. -/
theorem trapSites_abort {p : StraightProgram} (h : p.ending = .abort) :
    p.trapSites.lookup p.bindings.length = some p.endSpan := by
  unfold StraightProgram.trapSites
  rw [lookup_append_skip _ _ _ fun q hq => by have := bindingSites_bounds 0 p.bindings q hq; omega, h]
  simp

/-! ### Body simulation -/

/-- How a Core outcome relates to the source result: a Core terminal is the source's terminal,
with its Core site resolving through `sites` to the source's written span. A stuck Core state
constrains nothing (Core safety excludes it). -/
def Matches (sites : List (Nat × Surface0.Span)) : ConcreteSpec.Outcome → Slice1Source.Result → Prop
  | .done o, src => ∃ so, src = .done so ∧
      o.mapSite (fun site => sites.lookup site.id) = so.mapSite some
  | .stuck _, _ => True
  | .outOfFuel, _ => False

/-- The Core terminator of a prepared program. -/
def endingOf (p : StraightProgram) : Terminator :=
  match p.ending with
  | .ret a _ => .ret a.toCore
  | .abort => .abort ⟨p.bindings.length⟩

/-- Every Core declaration is a declared source struct. -/
def DeclsOf (Δ : Decls) (decls : List String) : Prop :=
  ∀ n d, findDecl Δ ⟨n⟩ = some d → decls.contains n = true

theorem lookup_none_of_not_mem {scope : Scope} {name : String} (h : name ∉ scope.map Prod.fst) :
    scope.lookup name = none := by
  induction scope with
  | nil => rfl
  | cons q rest ih =>
    obtain ⟨k, v⟩ := q
    simp only [List.map_cons, List.mem_cons, not_or] at h
    rw [lookup_cons_ne h.1]
    exact ih h.2

theorem binder_ok {decls : List String} {scope : Scope} {name : String} {span : Surface0.Span}
    {bound : Option String} (h : binder decls scope name span = .ok bound) :
    (bound = none ∧ name = "_") ∨ (bound = some name ∧ scope.lookup name = none) := by
  unfold binder at h
  split at h
  · cases h; exact .inl ⟨rfl, ‹_›⟩
  · split at h
    · cases h
    · split at h
      · cases h
      · cases h
        rename_i hfresh _
        refine .inr ⟨rfl, lookup_none_of_not_mem ?_⟩
        simp only [Core.Slice0Rules.FreshLocal, Decidable.not_not, List.mem_append, not_or] at hfresh
        exact hfresh.2

theorem annotation_ok {decls : List String} {context : CoreContext} {position : Nat}
    {span : Surface0.Span} {ty : Ty} {ty' : StraightType}
    (h : annotation decls context position span ty = .ok ty') :
    (ty = Surface1.u8 ∧ ty' = .u8) ∨ ∃ name, ty = .struct name ∧ ty' = .nominal name := by
  unfold annotation annotationUsing at h
  split at h
  · cases h; exact .inl ⟨rfl, rfl⟩
  · split at h
    · cases h; exact .inr ⟨_, rfl, rfl⟩
    · cases h
  · cases h

/-- The source checks an annotation at run time; Core typing gives it. -/
theorem annot_value {Δ : Decls} {ty : Ty} {ty' : StraightType} {v : Val} {sv : Slice1Source.Value}
    (hann : (ty = Surface1.u8 ∧ ty' = .u8) ∨ ∃ name, ty = .struct name ∧ ty' = .nominal name)
    (hv : VTy Δ v ty'.toCore) (hr : ValRel sv v) : sv.ty = ty := by
  rcases hann with ⟨rfl, rfl⟩ | ⟨name, rfl, rfl⟩
  · cases hr with
    | byte n => rfl
    | struct n => cases hv
  · cases hr with
    | byte n => cases hv
    | struct n => cases hv; rfl

theorem undeclared {Δ : Decls} {decls : List String} {n : String} {t : Ty}
    (hv : VTy Δ (.struct ⟨n⟩ []) t) (hdecl : DeclsOf Δ decls) (hn : decls.contains n = false) : False := by
  cases hv with
  | struct hd _ =>
    have := hdecl n _ hd
    rw [hn] at this
    cases this

theorem let_typed {ev : Ctx → Expr → Bool} {Δ : Decls} {Γ Γ' : Ctx} {bd : Binder} {t : Ty} {e : Expr}
    (h : StmtOkWith ev Δ Γ (.let_ bd t e) Γ') : ∃ Γu, HasType Δ Γ.tys e t ∧ Uses Δ Γ e Γu := by
  cases h with
  | let_ ht _ hu _ => exact ⟨_, ht, hu⟩
  | letWild ht _ _ hu => exact ⟨_, ht, hu⟩

theorem letStruct_typed {ev : Ctx → Expr → Bool} {Δ : Decls} {Γ Γ' : Ctx} {sn : Name}
    {pat : List (Name × Binder)} {e : Expr} (h : StmtOkWith ev Δ Γ (.letStruct sn pat e) Γ') :
    ∃ Γu, HasType Δ Γ.tys e (.struct sn) ∧ Uses Δ Γ e Γu := by
  cases h with
  | letStruct ht _ _ _ hu _ => exact ⟨_, ht, hu⟩

/-- The first trapping binding of a block ends the body there, at its position. -/
theorem TrapIn.exec {Δ : Decls} {cenv : Env} {new : List LocatedStraightBinding} {src}
    (h : TrapIn Δ cenv new src) (position : Nat) (rest : List Stmt) (r : Terminator) :
    ∃ pre b post k, new = pre ++ b :: post ∧
      Exec Δ position cenv (coreOf new ++ rest) r (.done (.trapped k.kind ⟨position + pre.length⟩)) ∧
      src = .error (.trap k b.operationSpan) ∧ b.statement.traps = true := by
  obtain ⟨pre, b, post, env', k, rfl, hs, ht, hsrc⟩ := h
  refine ⟨pre, b, post, k, rfl, ?_, hsrc, trap_traps ht⟩
  rw [coreOf_split]
  have hlen : (coreOf pre).length = pre.length := List.length_map _
  rw [← hlen]
  exact hs.trap ht position

theorem trap_matches {p : StraightProgram} {old pre post : List LocatedStraightBinding}
    {b : LocatedStraightBinding} {k : Trap} {n : Nat}
    (hp : p.bindings = old ++ (pre ++ b :: post)) (hold : old.length = n) (ht : b.statement.traps = true) :
    Matches p.trapSites (.done (.trapped k.kind ⟨n + pre.length⟩))
      (Slice1Source.Fault.trap k b.operationSpan).result := by
  refine ⟨_, rfl, ?_⟩
  have h := trapSites_binding (pre := old ++ pre) (post := post) (b := b)
    (by rw [hp, List.append_assoc]) ht
  rw [List.length_append, hold] at h
  simp [Transition.SourceOutcome.mapSite, h]

theorem ret_matches {Δ : Decls} {sites : List (Nat × Surface0.Span)} {position : Nat} {E E' : Env}
    {a : Atom} {x : Int} {decls : List String} {senv senv' : SEnv} {value : Surface1.Expr}
    {operand sp : Surface0.Span}
    (ha : evalAtom Δ E a = .ok (.int .u8 x, E'))
    (hsrc : Slice1Source.evalExpr decls senv value = .ok (.byte x, senv')) :
    Matches sites (retOutcome Δ position E a) (Slice1Source.evalBody decls senv [.ret value operand sp]) := by
  simp only [retOutcome, ha, Slice1Source.evalBody, hsrc]
  by_cases hr : 0 ≤ x ∧ x < 256
  · simp only [hr, and_self, ↓reduceDIte]
    exact ⟨_, rfl, rfl⟩
  · simp only [hr, ↓reduceDIte]
    trivial

theorem length_of_reverse {s₁ s : State1} {new : List LocatedStraightBinding}
    (h : s₁.bindings.reverse = s.bindings.reverse ++ new) :
    s₁.bindings.length = s.bindings.length + new.length := by
  have := congrArg List.length h
  simpa using this

theorem coreOf_length (bs : List LocatedStraightBinding) : (coreOf bs).length = bs.length :=
  List.length_map _

section Source
variable {decls : List String} {senv senv' : SEnv} {name : String} {rhs : Surface1.Expr}
  {nameSpan rs sp : Surface0.Span} {rest : List Surface1.Statement}

theorem src_bind_err {tail : Surface1.LetTail} {f : Slice1Source.Fault}
    (hf : Slice1Source.evalExpr decls senv rhs = .error f) :
    Slice1Source.evalBody decls senv (.bind name tail rhs nameSpan rs sp :: rest) = f.result := by
  simp only [Slice1Source.evalBody, Slice1Source.execBind, hf, bind, Except.bind]

theorem src_typed_ok {ty : Ty} {tySpan : Surface0.Span} {sv : Slice1Source.Value}
    (hsrc : Slice1Source.evalExpr decls senv rhs = .ok (sv, senv')) (hty : sv.ty = ty) :
    Slice1Source.evalBody decls senv (.bind name (.typed ty tySpan) rhs nameSpan rs sp :: rest) =
      Slice1Source.evalBody decls (if name = "_" then senv' else (name, some sv) :: senv') rest := by
  simp [Slice1Source.evalBody, Slice1Source.execBind, hsrc, hty, bind, Except.bind, pure, Except.pure]

theorem src_destructure_ok {close : Surface0.Span}
    (hsrc : Slice1Source.evalExpr decls senv rhs = .ok (.emptyStruct name, senv')) :
    Slice1Source.evalBody decls senv (.bind name (.destructure close) rhs nameSpan rs sp :: rest) =
      Slice1Source.evalBody decls senv' rest := by
  simp [Slice1Source.evalBody, Slice1Source.execBind, hsrc, bind, Except.bind, pure, Except.pure,
    Slice1Source.Value.ty]

theorem src_ret_err {value : Surface1.Expr} {operand : Surface0.Span} {f : Slice1Source.Fault}
    (hf : Slice1Source.evalExpr decls senv value = .error f) :
    Slice1Source.evalBody decls senv [.ret value operand sp] = f.result := by
  simp only [Slice1Source.evalBody, hf]

end Source

/-- Preparing a body and running its Core statements simulates the source run of the body: on
every Core terminal, the source reaches the same terminal, with the Core trap site resolving
through the prepared trap sites to the source's written span. -/
theorem body_sim {Δ : Decls} (hΔ : Linear Δ) {ev : Ctx → Expr → Bool} {decls : List String}
    (hdecl : DeclsOf Δ decls) {declarations : List (Name × Surface0.Span)} {context : CoreContext}
    {closeBrace : Surface0.Span} {p : StraightProgram} (stmts : List Surface1.Statement) :
    ∀ {scope : Scope} {s : State1} {senv : SEnv} {cenv : Env} {Γ : Ctx}
      {new : List LocatedStraightBinding},
      body1 decls declarations context closeBrace scope s stmts = .ok p →
      p.bindings = s.bindings.reverse ++ new →
      Inv scope s.next senv cenv → Corr Δ Γ cenv → BodyOkWith ev Δ Γ (coreOf new) (endingOf p) →
      ∃ o, Exec Δ s.bindings.length cenv (coreOf new) (endingOf p) o ∧
        Matches p.trapSites o (Slice1Source.evalBody decls senv stmts) := by
  induction stmts with
  | nil => intro scope s senv cenv Γ new h; simp [body1, body1Using, throw, throwThe, MonadExceptOf.throw] at h
  | cons stmt rest ih =>
    intro scope s senv cenv Γ new h hp hinv hc hb
    cases stmt with
    | bind name tail rhs nameSpan rs sp =>
      cases tail with
      | typed ty tySpan =>
        obtain ⟨bound, ty', rhs', s₁, hbd, hann, hexp, hk⟩ := body1_typed h
        obtain ⟨⟨new_e, hne⟩, hle⟩ := expr1_state rhs hexp
        have hlen₁ := length_of_reverse hne
        have hannot := annotation_ok hann
        rcases hk with ⟨rfl, hk⟩ | ⟨written, rfl, hk⟩
        · have hname : name = "_" := by
            rcases binder_ok hbd with ⟨_, h⟩ | ⟨h, _⟩
            · exact h
            · cases h
          obtain ⟨_, new₂, hp₂⟩ := body1_shape rest hk
          have hnew : new = new_e ++
              ⟨.bind .wild ty' rhs'.expr, rhs'.span, nameSpan, rhs'.operands, .unnamed none,
            rhs'.constructorSpan⟩ :: new₂ := by
            have := hp.symm.trans hp₂
            simp only [State1.emit, List.reverse_cons, hne, List.append_assoc, List.cons_append,
              List.nil_append] at this
            exact List.append_cancel_left this
          subst hnew
          rw [coreOf_append, coreOf_cons] at hb ⊢
          rcases expr_sim hΔ decls scope s.next rhs hexp hne (Nat.le_refl _) hinv hc hb with htrap |
              ⟨cenv₁, Γ₁, hseq, hc₁, hb₁, _, _, hsim⟩
          · obtain ⟨pre, b', post, k, rfl, hexec, hsrc, ht⟩ := htrap.exec s.bindings.length _ (endingOf p)
            refine ⟨_, hexec, ?_⟩
            rw [src_bind_err hsrc]
            exact trap_matches (old := s.bindings.reverse) (by rw [hp, List.append_assoc, List.cons_append]) (by simp) ht
          dsimp only [StraightBinding.toCore] at hb₁
          obtain ⟨Γ₂, hst, hb₂⟩ := body_uncons hb₁
          obtain ⟨_, ht, hu⟩ := let_typed hst
          rcases evalExpr_safe hc₁ ht hu with ⟨k, hk'⟩ | ⟨v, env', he, hv, _, _⟩
          · rw [hk'] at hsim
            have hx : execStmt Δ cenv₁ (.let_ .wild ty'.toCore rhs'.expr.toCore) = .trap k := by
              simp [execStmt, hk']
            have hexec := hseq.trap hx s.bindings.length (ys := coreOf new₂) (r := endingOf p)
            rw [coreOf_length] at hexec
            refine ⟨_, hexec, ?_⟩
            rw [src_bind_err hsim]
            exact trap_matches (old := s.bindings.reverse) hp (by simp) (trap_traps (b := .bind .wild ty' rhs'.expr) hx)
          rw [he] at hsim
          rcases hsim with ⟨sv, senv', hsrc, hrel, hinv'⟩ | ⟨n, rfl, hn, _⟩
          · have hty := annot_value hannot hv hrel
            have hx : execStmt Δ cenv₁ (.let_ .wild ty'.toCore rhs'.expr.toCore) = .ok env' := by
              simp [execStmt, he]
            rcases execStmt_safe hc₁ hst with ⟨k, hk'⟩ | ⟨env₂, hx₂, hc₂⟩
            · rw [hx] at hk'; cases hk'
            rw [hx] at hx₂
            cases hx₂
            obtain ⟨o, hexec, hm⟩ := ih hk hp₂ (hinv'.mono hle) hc₂ hb₂
            simp only [State1.emit, List.length_cons, hlen₁] at hexec
            refine ⟨o, hseq.exec ?_, ?_⟩
            · rw [coreOf_length]; exact .step hx hexec
            · rw [src_typed_ok hsrc hty, hname]
              simpa using hm
          · exact absurd (undeclared hv hdecl hn) id
        · obtain ⟨hwritten, hfresh⟩ : written = name ∧ scope.lookup name = none := by
            rcases binder_ok hbd with ⟨h, _⟩ | ⟨h, hf⟩
            · cases h
            · cases h; exact ⟨rfl, hf⟩
          subst hwritten
          have hname : written ≠ "_" := by
            intro h
            simp only [binder, h, ↓reduceIte] at hbd
            cases hbd
          obtain ⟨_, new₂, hp₂⟩ := body1_shape rest hk
          have hnew : new = new_e ++ ⟨.bind (.name ⟨s₁.next⟩) ty' rhs'.expr, rhs'.span, nameSpan,
              rhs'.operands, .named ⟨written⟩, rhs'.constructorSpan⟩ :: new₂ := by
            have := hp.symm.trans hp₂
            simp only [State1.emit, List.reverse_cons, hne, List.append_assoc, List.cons_append,
              List.nil_append] at this
            exact List.append_cancel_left this
          subst hnew
          rw [coreOf_append, coreOf_cons] at hb ⊢
          rcases expr_sim hΔ decls scope s.next rhs hexp hne (Nat.le_refl _) hinv hc hb with htrap |
              ⟨cenv₁, Γ₁, hseq, hc₁, hb₁, _, _, hsim⟩
          · obtain ⟨pre, b', post, k, rfl, hexec, hsrc, ht⟩ := htrap.exec s.bindings.length _ (endingOf p)
            refine ⟨_, hexec, ?_⟩
            rw [src_bind_err hsrc]
            exact trap_matches (old := s.bindings.reverse) (by rw [hp, List.append_assoc, List.cons_append]) (by simp) ht
          dsimp only [StraightBinding.toCore] at hb₁
          obtain ⟨Γ₂, hst, hb₂⟩ := body_uncons hb₁
          obtain ⟨_, ht, hu⟩ := let_typed hst
          rcases evalExpr_safe hc₁ ht hu with ⟨k, hk'⟩ | ⟨v, env', he, hv, _, _⟩
          · rw [hk'] at hsim
            have hx : execStmt Δ cenv₁ (.let_ (.name ⟨s₁.next⟩) ty'.toCore rhs'.expr.toCore) = .trap k := by
              simp [execStmt, hk']
            have hexec := hseq.trap hx s.bindings.length (ys := coreOf new₂) (r := endingOf p)
            rw [coreOf_length] at hexec
            refine ⟨_, hexec, ?_⟩
            rw [src_bind_err hsim]
            exact trap_matches (old := s.bindings.reverse) hp (by simp)
              (trap_traps (b := .bind (.name ⟨s₁.next⟩) ty' rhs'.expr) hx)
          rw [he] at hsim
          rcases hsim with ⟨sv, senv', hsrc, hrel, hinv'⟩ | ⟨n, rfl, hn, _⟩
          · have hty := annot_value hannot hv hrel
            have hx : execStmt Δ cenv₁ (.let_ (.name ⟨s₁.next⟩) ty'.toCore rhs'.expr.toCore) =
                .ok ((⟨s₁.next⟩, .val v) :: env') := by
              simp [execStmt, he]
            rcases execStmt_safe hc₁ hst with ⟨k, hk'⟩ | ⟨env₂, hx₂, hc₂⟩
            · rw [hx] at hk'; cases hk'
            rw [hx] at hx₂
            cases hx₂
            obtain ⟨o, hexec, hm⟩ := ih hk hp₂ ((hinv'.mono hle).bind hfresh hrel) hc₂ hb₂
            simp only [State1.emit, List.length_cons, hlen₁] at hexec
            refine ⟨o, hseq.exec ?_, ?_⟩
            · rw [coreOf_length]; exact .step hx hexec
            · rw [src_typed_ok hsrc hty]
              simpa [hname] using hm
          · exact absurd (undeclared hv hdecl hn) id
      | destructure close =>
        obtain ⟨_, rhs', s₁, hexp, hk⟩ := body1_destructure h
        obtain ⟨⟨new_e, hne⟩, hle⟩ := expr1_state rhs hexp
        have hlen₁ := length_of_reverse hne
        obtain ⟨_, new₂, hp₂⟩ := body1_shape rest hk
        have hnew : new = new_e ++
            ⟨.destructure ⟨name⟩ rhs'.expr, rhs'.span, nameSpan, rhs'.operands, .unnamed none,
            rhs'.constructorSpan⟩ :: new₂ := by
          have := hp.symm.trans hp₂
          simp only [State1.emit, List.reverse_cons, hne, List.append_assoc, List.cons_append,
            List.nil_append] at this
          exact List.append_cancel_left this
        subst hnew
        rw [coreOf_append, coreOf_cons] at hb ⊢
        rcases expr_sim hΔ decls scope s.next rhs hexp hne (Nat.le_refl _) hinv hc hb with htrap |
            ⟨cenv₁, Γ₁, hseq, hc₁, hb₁, _, _, hsim⟩
        · obtain ⟨pre, b', post, k, rfl, hexec, hsrc, ht⟩ := htrap.exec s.bindings.length _ (endingOf p)
          refine ⟨_, hexec, ?_⟩
          rw [src_bind_err hsrc]
          exact trap_matches (old := s.bindings.reverse) (by rw [hp, List.append_assoc, List.cons_append]) (by simp) ht
        dsimp only [StraightBinding.toCore] at hb₁
        obtain ⟨Γ₂, hst, hb₂⟩ := body_uncons hb₁
        obtain ⟨_, ht, hu⟩ := letStruct_typed hst
        rcases evalExpr_safe hc₁ ht hu with ⟨k, hk'⟩ | ⟨v, env', he, hv, _, _⟩
        · rw [hk'] at hsim
          have hx : execStmt Δ cenv₁ (.letStruct ⟨name⟩ [] rhs'.expr.toCore) = .trap k := by
            simp [execStmt, hk']
          have hexec := hseq.trap hx s.bindings.length (ys := coreOf new₂) (r := endingOf p)
          rw [coreOf_length] at hexec
          refine ⟨_, hexec, ?_⟩
          rw [src_bind_err hsim]
          exact trap_matches (old := s.bindings.reverse) hp (by simp) (trap_traps (b := .destructure ⟨name⟩ rhs'.expr) hx)
        rw [he] at hsim
        rcases hsim with ⟨sv, senv', hsrc, hrel, hinv'⟩ | ⟨n, rfl, hn, _⟩
        · cases hrel with
          | byte _ => cases hv
          | struct n =>
            cases hv
            have hx : execStmt Δ cenv₁ (.letStruct ⟨name⟩ [] rhs'.expr.toCore) = .ok env' := by
              simp [execStmt, he, destructure]
            rcases execStmt_safe hc₁ hst with ⟨k, hk'⟩ | ⟨env₂, hx₂, hc₂⟩
            · rw [hx] at hk'; cases hk'
            rw [hx] at hx₂
            cases hx₂
            obtain ⟨o, hexec, hm⟩ := ih hk hp₂ (hinv'.mono hle) hc₂ hb₂
            simp only [State1.emit, List.length_cons, hlen₁] at hexec
            refine ⟨o, hseq.exec ?_, ?_⟩
            · rw [coreOf_length]; exact .step hx hexec
            · rw [src_destructure_ok hsrc]; exact hm
        · exact absurd (undeclared hv hdecl hn) id
    | ret value operand sp =>
      obtain ⟨rhs', s₁, hexp, rfl, hpdef⟩ := body1_ret h
      subst hpdef
      obtain ⟨⟨new_e, hne⟩, hle⟩ := expr1_state value hexp
      have hlen₁ := length_of_reverse hne
      rcases asAtom_cases rhs' s₁ with hla | ⟨a, rfl, hla⟩
      · obtain ⟨hl1, _, hl3⟩ := bindTemp_eq rhs' s₁
        simp only [hla, hl1, hl3] at hp hb ⊢
        have hnew : new = new_e ++ [tempBinding rhs' s₁.next] := by
          rw [hne, List.append_assoc] at hp
          exact (List.append_cancel_left hp).symm
        subst hnew
        rw [coreOf_append] at hb ⊢
        rcases expr_sim hΔ decls scope s.next value hexp hne (Nat.le_refl _) hinv hc hb with htrap |
            ⟨cenv₁, Γ₁, hseq, hc₁, hb₁, _, hin, hsim⟩
        · obtain ⟨pre, b', post, k, rfl, hexec, hsrc, ht⟩ := htrap.exec s.bindings.length _ _
          refine ⟨_, hexec, ?_⟩
          rw [src_ret_err hsrc]
          exact trap_matches (old := s.bindings.reverse) (post := post ++ [tempBinding rhs' s₁.next])
            (by rw [hne]; simp) (by simp) ht
        obtain ⟨Γ₂, hst, _⟩ := body_uncons hb₁
        rcases temp_sim hsim hin hc₁ hst (by omega : s.next ≤ s₁.next) (by omega : s.next ≤ s₁.next) with
          ⟨k, hk, hsrc⟩ | ⟨cenv₂, x, senv', hstep, _, hsrc, _, hev, _⟩
        · have hexec := hseq.trap hk s.bindings.length (ys := []) (r := .ret (.copy ⟨s₁.next⟩))
          rw [coreOf_length] at hexec
          refine ⟨_, hexec, ?_⟩
          rw [src_ret_err hsrc]
          exact trap_matches (old := s.bindings.reverse) (post := []) (by rw [hne]; simp) (by simp)
            (trap_traps (b := (tempBinding rhs' s₁.next).statement) hk)
        · refine ⟨_, hseq.exec (.step hstep .finish), ?_⟩
          exact ret_matches hev hsrc
      · simp only [hla] at hp hb ⊢
        have hnew : new_e = new := by
          rw [hne] at hp
          exact List.append_cancel_left hp
        subst hnew
        rw [← List.append_nil (coreOf new_e)] at hb ⊢
        rcases expr_sim hΔ decls scope s.next value hexp hne (Nat.le_refl _) hinv hc hb with htrap |
            ⟨cenv₁, Γ₁, hseq, hc₁, _, _, _, hsim⟩
        · obtain ⟨pre, b', post, k, rfl, hexec, hsrc, ht⟩ := htrap.exec s.bindings.length _ _
          refine ⟨_, hexec, ?_⟩
          rw [src_ret_err hsrc]
          exact trap_matches (old := s.bindings.reverse) (post := post) hne (by simp) ht
        rcases kept_sim hsim with ⟨x, senv', hev, hsrc, _⟩ | ⟨w, hst⟩
        · exact ⟨_, hseq.exec .finish, ret_matches hev hsrc⟩
        · refine ⟨_, hseq.exec .finish, ?_⟩
          simp [endingOf, finish, retOutcome, hst, Matches]
    | call name site sp =>
      obtain ⟨rfl, rfl, hpdef⟩ := body1_call h
      subst hpdef
      have hnew : new = [] := by simpa using hp
      subst hnew
      refine ⟨_, .finish, _, rfl, ?_⟩
      have := trapSites_abort (p := ⟨declarations, s.bindings.reverse, .abort, site⟩) rfl
      simp only [Transition.SourceOutcome.mapSite]
      exact congrArg _ this

/-! ### Source and Core agree -/

theorem prepare_body {src : Surface1.SourceProgram} {p : StraightProgram}
    (h : prepareSurface1 src = .ok p) :
    body1 src.declNames (src.decls.map fun d => (⟨d.name⟩, d.nameSpan)) (bodyContext src.body)
      src.closeBrace [] {} src.body = .ok p := by
  simp only [prepareSurface1_eq, declarationOrigins_result, List.reverse_nil, List.nil_append, bind, Except.bind] at h
  cases hr : declsChecked (bodyContext src.body) .empty 0 src.decls with
  | error e => rw [hr] at h; cases h
  | ok u =>
    rw [hr] at h
    by_cases hn : src.name = "main"
    · simpa [Core.Slice0Rules.EntryName, hn, pure, Except.pure] using h
    · simp [Core.Slice0Rules.EntryName, hn, throw, throwThe, MonadExceptOf.throw] at h

private theorem declsChecked_checkDeclsFrom {context : CoreContext} :
    ∀ (ds : List Surface1.Decl) (seen : NameTrie Unit) (names : List String),
      seen.Represents (names.map ConcreteSpec.Name.mk) → ∀ index,
      declsChecked context seen index ds = .ok () →
      checkDeclsFrom (names.map Name.mk) index
        (ds.map fun d => ({ name := ⟨d.name⟩, copy := false, fields := [] } : StructDecl)) = .ok () := by
  intro ds
  induction ds with
  | nil => intro _ _ _ _ _; rfl
  | cons d rest ih =>
    intro seen names represented index h
    rw [declsChecked_cons context seen names represented] at h
    by_cases hd : d.name ∈ names
    · simp [hd] at h
    · by_cases hu : Surface0.UnreservedLocalName d.name
      · simp only [hd, hu, ↓reduceIte] at h
        have hseen : (⟨d.name⟩ : Name) ∉ names.map Name.mk := by
          simp only [List.mem_map, not_exists, not_and]
          intro x hx heq
          cases heq
          exact hd hx
        have hmain : (⟨d.name⟩ : Name) ≠ ⟨"main"⟩ := fun heq => hu.1 (congrArg Name.text heq)
        simp only [List.map_cons, checkDeclsFrom, hseen, hmain, ↓reduceIte, List.map_nil,
          firstRepeated?, rejectFound, bind, Except.bind]
        exact ih _ (d.name :: names) (represented.insert ⟨d.name⟩) (index + 1) h
      · simp [hd, hu] at h

/-- A prepared program passed preparation's declaration pass. -/
theorem prepare_decls {src : Surface1.SourceProgram} {purpose : Purpose} {p : StraightProgram}
    (h : prepareSurface1 src purpose = .ok p) :
    declsChecked (bodyContext src.body) .empty 0 src.decls = .ok () := by
  simp only [prepareSurface1_eq, declarationOrigins_result, List.reverse_nil, List.nil_append, bind, Except.bind] at h
  cases hr : declsChecked (bodyContext src.body) .empty 0 src.decls with
  | error e => rw [hr] at h; cases h
  | ok u => rfl

/-- **Declarations are preparation's.** Preparation makes every check Core's `checkDecls` makes
(a repeated name, a reserved name, and no fields in Slice 1), so Core admits the declarations of
every prepared program: Core refuses a prepared Slice 1 program only in its body. -/
theorem prepareSurface1_checkDecls {src : Surface1.SourceProgram} {purpose : Purpose}
    {p : StraightProgram} (h : prepareSurface1 src purpose = .ok p) :
    checkDecls (List.map Prod.snd p.decls) = .ok () := by
  have hbody := prepare_body (by rw [prepareSurface1_purpose_indep]; exact h)
  obtain ⟨hdecl, _⟩ := body1_shape src.body hbody
  have hcore : List.map Prod.snd p.decls =
      src.decls.map fun d => ({ name := ⟨d.name⟩, copy := false, fields := [] } : StructDecl) := by
    simp [StraightProgram.decls, hdecl, Function.comp_def]
  rw [hcore, checkDecls_eq_reference]
  exact declsChecked_checkDeclsFrom src.decls .empty [] NameTrie.represents_empty 0 (prepare_decls h)

/-- A prepared program's Core declarations are its written structs, all linear. -/
theorem prepared_decls {src : Surface1.SourceProgram} {p : StraightProgram}
    (hd : p.declarations = src.decls.map fun d => (⟨d.name⟩, d.nameSpan)) :
    Linear (List.map Prod.snd p.decls) ∧ DeclsOf (List.map Prod.snd p.decls) src.declNames := by
  have mem : ∀ d ∈ List.map Prod.snd p.decls, ∃ w ∈ src.decls, d = ⟨⟨w.name⟩, false, []⟩ := by
    intro d hdm
    simp only [StraightProgram.decls, hd, List.map_map, List.mem_map, Function.comp_def] at hdm
    obtain ⟨w, hw, rfl⟩ := hdm
    exact ⟨w, hw, rfl⟩
  refine ⟨fun d hdm => ?_, fun n d hfind => ?_⟩
  · obtain ⟨w, _, rfl⟩ := mem d hdm
    rfl
  · have hdm := List.mem_of_find?_eq_some hfind
    have hname := List.find?_some hfind
    obtain ⟨w, hw, rfl⟩ := mem d hdm
    simp only [beq_iff_eq, Name.mk.injEq] at hname
    simp only [Surface1.SourceProgram.declNames, List.contains_iff_mem, List.mem_map]
    exact ⟨w, hw, hname⟩

theorem sites_lookup (l : List (Nat × Surface0.Span)) (i : Nat) :
    (l.map fun (position, span) => ((⟨position⟩ : Core.SiteId), span)).lookup ⟨i⟩ = l.lookup i := by
  induction l with
  | nil => rfl
  | cons q rest ih =>
    obtain ⟨a, b⟩ := q
    by_cases h : i = a
    · subst h; simp [List.lookup]
    · have h₁ : ((⟨i⟩ : Core.SiteId) == ⟨a⟩) = false := by
        simp only [beq_eq_false_iff_ne, ne_eq, Core.SiteId.mk.injEq]; exact h
      have h₂ : (i == a) = false := by simp [h]
      simp only [List.map_cons, List.lookup, h₁, h₂]
      exact ih

/-- Slice 1 execution agreement. On a program the registered preparation elaborates and Core
types (with any arithmetic evidence, so on either route), the Core run and the source run both
reach a terminal, and they are the same terminal: the same exit code, or the same trap kind with
the Core site resolving, through the elaborated trap sites, to exactly the source's written span.
The typing premise is the Core checker's judgment; linearity of the declarations and their
agreement with the written structs are derived from preparation. -/
theorem execution_agrees {ev : Ctx → Expr → Bool} {src : Surface1.SourceProgram}
    {out : Surface1.Elaborated} (h : Surface1.elaborate src = some out)
    (typed : BodyOkWith ev out.core.decls [] out.core.body out.core.ending) :
    ∃ o so, run out.core (out.core.body.length + 1) = .done o ∧ Slice1Source.run src = .done so ∧
      o.mapSite (fun site => out.sites.lookup site) = so.mapSite some := by
  obtain ⟨p, hprep, rfl⟩ : ∃ p, prepareSurface1 src = .ok p ∧ out = Surface1.Elaborated.ofPrepared p := by
    simp only [Surface1.elaborate, Surface1.elaborateChecked] at h
    cases hp : prepareSurface1 src with
    | error e => rw [hp] at h; cases h
    | ok p => rw [hp] at h; cases h; exact ⟨p, rfl, rfl⟩
  have hbody := prepare_body hprep
  obtain ⟨hdecl, _⟩ := body1_shape src.body hbody
  obtain ⟨hlin, hof⟩ := prepared_decls hdecl
  have hinv : Inv [] ({} : State1).next [] [] :=
    ⟨fun _ _ h => (by cases h), fun _ _ h => (by cases h), fun _ _ _ h => (by cases h)⟩
  obtain ⟨o, hexec, hm⟩ := body_sim hlin hof src.body hbody (new := p.bindings) (by simp) hinv
    .nil typed
  have hrun : run (Surface1.Elaborated.ofPrepared p).core
      ((Surface1.Elaborated.ofPrepared p).core.body.length + 1) = o := exec_complete hexec
  cases o with
  | done o =>
    obtain ⟨so, hso, hagree⟩ := hm
    refine ⟨o, so, hrun, hso, ?_⟩
    rw [← hagree]
    cases o with
    | returned _ => rfl
    | trapped kind site =>
      simp only [Transition.SourceOutcome.mapSite, Surface1.Elaborated.ofPrepared]
      rw [sites_lookup]
  | stuck w => exact absurd hrun (runBody_safe typed .nil _ 0 w)
  | outOfFuel => exact absurd rfl (exec_ne_outOfFuel hexec)

/-- On the static route: a checked elaborated program. -/
theorem checked_execution_agrees {src : Surface1.SourceProgram} {out : Surface1.Elaborated}
    (h : Surface1.elaborate src = some out) (checked : Checked out.core) :
    ∃ o so, run out.core (out.core.body.length + 1) = .done o ∧ Slice1Source.run src = .done so ∧
      o.mapSite (fun site => out.sites.lookup site) = so.mapSite some :=
  execution_agrees h checked.2

end ConcreteSpec.Proofs.Surface1Execution
