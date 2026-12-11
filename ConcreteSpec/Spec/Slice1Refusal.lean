import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Admission.Types

/-!
# The Core refusal a Slice 1 program owes

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). Part of `ConcreteSpec.Spec`.

Which obligation a refused program fails first, and at which written occurrence, stated with the
judgments of `Slice1Ownership.lean` and `Statics.lean` (`HasType`, `AtomTy`, `UseAtom`, `Uses`,
`StmtOkWith`, `PatOk`, `PatFresh`, `DeclsOk`) and never with the checker. Each relation lists the
applicable failures of one construct in its tie priority, and each later failure assumes the
earlier obligations hold:

* a binding's binder freshness, then its expression's typing (atoms in operand order, then the
  operation), then its reads in operand order, then arithmetic evidence, then disposal (a wildcard)
  or the struct and pattern (a destructure);
* a return's operand typing, then its read, then the finishing checks over the context in order;
* declarations by index: a repeated name, then the reserved name, then a repeated field.

`checkProgramWith_error_iff_refused` (`Proofs/CoreRefusal.lean`) proves the executable checker
refuses with exactly the refusal `CoreRefused` owes.
-/

namespace ConcreteSpec
open Core (AList)
open Admission (AtomTypeFailure OperandTypeFailure Reason Refusal Locus Fault)

/-- The Core reads of an expression, in evaluation order; an operand slot indexes this list. -/
def Expr.atoms : Expr → List Atom
  | .atom a => [a]
  | .add l r => [l, r]
  | .mk _ fs => List.map Prod.snd fs

/-- `x` is the first element of `xs` equal to an earlier one. -/
def FirstRepeat {α : Type} (xs : List α) (x : α) : Prop :=
  ∃ pre post, xs = pre ++ x :: post ∧ x ∈ pre ∧ pre.Nodup

/-- `a` is the first element of `xs` satisfying `P`. -/
def FirstWhere {α : Type} (P : α → Prop) (xs : List α) (a : α) : Prop :=
  ∃ pre post, xs = pre ++ a :: post ∧ P a ∧ ∀ b ∈ pre, ¬ P b

/-- The element at index `i` is the first refused one, refused with `b`. -/
def FirstRefused {α β : Type} (R : α → β → Prop) (xs : List α) (i : Nat) (b : β) : Prop :=
  ∃ h : i < xs.length, R xs[i] b ∧ ∀ (j : Nat) (hj : j < i) (b' : β),
    ¬ R (xs[j]'(Nat.lt_trans hj h)) b'

/-! ### Typing -/

/-- An atom has no type: a literal outside its type's range, or an unbound local. -/
inductive AtomUntyped (Γ : TyCtx) : Atom → AtomTypeFailure → Prop where
  | range {t n} : t.inRange n = false → AtomUntyped Γ (.int t n) (.outOfRange t n)
  | copy {x} : AList.lookup Γ x = none → AtomUntyped Γ (.copy x) (.unbound x)
  | move {x} : AList.lookup Γ x = none → AtomUntyped Γ (.move x) (.unbound x)

/-- An addition operand is refused: it has no type, or a type other than an integer. -/
inductive OperandRefused (Δ : Decls) (Γ : TyCtx) (a : Atom) : OperandTypeFailure → Prop where
  | untyped {c} : AtomUntyped Γ a c → OperandRefused Δ Γ a (.atomFailure c)
  | notInteger {ty} : HasType Δ Γ (.atom a) ty → (∀ t, ty ≠ .scalar (.int t)) →
      OperandRefused Δ Γ a (.wrongType ty)

/-- A field initializer of a struct literal is refused: the field is undeclared, or the initializer
has no type, or a type other than the field's. -/
inductive FieldRefused (Δ : Decls) (Γ : TyCtx) (d : StructDecl) : Name × Atom → Reason → Prop where
  | undeclared {f a} : AList.lookup d.fields f = none →
      FieldRefused Δ Γ d (f, a) (.unknownStructField d.name f)
  | untyped {f a st c} : AList.lookup d.fields f = some st → AtomUntyped Γ a c →
      FieldRefused Δ Γ d (f, a) (.structFieldType d.name f a st (.atomFailure c))
  | mistyped {f a st ty} : AList.lookup d.fields f = some st → HasType Δ Γ (.atom a) ty →
      ty ≠ .scalar st → FieldRefused Δ Γ d (f, a) (.structFieldType d.name f a st (.wrongType ty))

/-- The first typing obligation of `e` at the expected type `t` that fails, at its occurrence. -/
inductive ExprRefused (Δ : Decls) (Γ : TyCtx) : Expr → Ty → Fault → Prop where
  | atomUnbound {a t x} : AtomUntyped Γ a (.unbound x) →
      ExprRefused Δ Γ (.atom a) t (.operand 0, .unknownBinding x)
  | atomRange {a t ty n} : AtomUntyped Γ a (.outOfRange ty n) →
      ExprRefused Δ Γ (.atom a) t (.operand 0, .literalOutOfRange ty n)
  | atomType {a t ty} : HasType Δ Γ (.atom a) ty → ty ≠ t →
      ExprRefused Δ Γ (.atom a) t (.operand 0, .expressionType t ty)
  | addLeft {l r t c} : OperandRefused Δ Γ l c →
      ExprRefused Δ Γ (.add l r) t (.operand 0, .additionOperandType l c)
  | addRight {l r t lt c} : AtomTy Γ l (.int lt) → OperandRefused Δ Γ r c →
      ExprRefused Δ Γ (.add l r) t (.operand 1, .additionOperandType r c)
  | addMismatch {l r t lt rt} : AtomTy Γ l (.int lt) → AtomTy Γ r (.int rt) → lt ≠ rt →
      ExprRefused Δ Γ (.add l r) t (.operation, .additionTypeMismatch l r lt rt)
  | addType {l r t it} : HasType Δ Γ (.add l r) (.scalar (.int it)) → .scalar (.int it) ≠ t →
      ExprRefused Δ Γ (.add l r) t (.operation, .expressionType t (.scalar (.int it)))
  | mkUnknown {s fs t} : findDecl Δ s = none →
      ExprRefused Δ Γ (.mk s fs) t (.constructorName, .unknownStruct s)
  | mkRepeat {s d fs t f} : findDecl Δ s = some d → FirstRepeat (List.map Prod.fst fs) f →
      ExprRefused Δ Γ (.mk s fs) t (.operation, .duplicateStructInitializer d.name f)
  | mkField {s d fs t i r} : findDecl Δ s = some d → (List.map Prod.fst fs).Nodup →
      FirstRefused (FieldRefused Δ Γ d) fs i r → ExprRefused Δ Γ (.mk s fs) t (.operand i, r)
  | mkMissing {s d fs t q} : findDecl Δ s = some d → (List.map Prod.fst fs).Nodup →
      (∀ p ∈ fs, ∃ st, AList.lookup d.fields p.1 = some st ∧ AtomTy Γ p.2 st) →
      FirstWhere (fun q : Name × STy => AList.lookup fs q.1 = none) d.fields q →
      ExprRefused Δ Γ (.mk s fs) t (.operation, .missingStructField d.name q.1)
  | mkType {s fs t} : HasType Δ Γ (.mk s fs) (.struct s) → .struct s ≠ t →
      ExprRefused Δ Γ (.mk s fs) t (.operation, .expressionType t (.struct s))

/-! ### Reads -/

/-- A read is refused (`ReadAllowed`): the local is unbound or moved, or the read mode disagrees
with the local's type. -/
inductive ReadRefused (Δ : Decls) (Γ : Ctx) : Atom → Reason → Prop where
  | copyUnbound {x} : AList.lookup Γ x = none → ReadRefused Δ Γ (.copy x) (.unknownBinding x)
  | moveUnbound {x} : AList.lookup Γ x = none → ReadRefused Δ Γ (.move x) (.unknownBinding x)
  | copyMoved {x e} : AList.lookup Γ x = some e → e.live = false →
      ReadRefused Δ Γ (.copy x) (.movedBinding x)
  | moveMoved {x e} : AList.lookup Γ x = some e → e.live = false →
      ReadRefused Δ Γ (.move x) (.movedBinding x)
  | copyLinear {x e} : AList.lookup Γ x = some e → e.live = true → e.ty.isCopy Δ = false →
      ReadRefused Δ Γ (.copy x) (.copyOfLinear x)
  | moveCopy {x e} : AList.lookup Γ x = some e → e.live = true → e.ty.isCopy Δ = true →
      ReadRefused Δ Γ (.move x) (.moveOfCopy x)

/-- The read at slot `i` is the first refused one: every earlier read is allowed, in order. -/
def ReadsRefused (Δ : Decls) (Γ : Ctx) (as : List Atom) (i : Nat) (r : Reason) : Prop :=
  ∃ (Γ' : Ctx) (h : i < as.length), UseAtoms Δ Γ (as.take i) Γ' ∧ ReadRefused Δ Γ' as[i] r

/-! ### Statements -/

/-- The first failing obligation of a binding's expression: typing, then reads, then evidence. -/
def StmtExprRefused (evidence : Ctx → Expr → Bool) (Δ : Decls) (Γ : Ctx) (t : Ty) (e : Expr)
    (f : Fault) : Prop :=
  ExprRefused Δ Γ.tys e t f ∨
    (HasType Δ Γ.tys e t ∧ ∃ i r, ReadsRefused Δ Γ e.atoms i r ∧ f = (.operand i, r)) ∨
    (HasType Δ Γ.tys e t ∧ (∃ Γ₁, Uses Δ Γ e Γ₁) ∧ evidence Γ e = false ∧
      f = (.operation, .additionOverflowUnproven))

/-- A destructuring pattern is refused (`PatOk`): a repeated field, then an undeclared field, then
a declared field the pattern omits. -/
inductive PatRefused (d : StructDecl) (pat : List (Name × Binder)) : Reason → Prop where
  | repeated {f} : FirstRepeat (pat.map Prod.fst) f → PatRefused d pat (.duplicatePatternField d.name f)
  | undeclared {p} : (pat.map Prod.fst).Nodup →
      FirstWhere (fun p : Name × Binder => AList.lookup d.fields p.1 = none) pat p →
      PatRefused d pat (.unknownPatternField d.name p.1)
  | missing {q} : (pat.map Prod.fst).Nodup → (∀ p ∈ pat, ∃ st, AList.lookup d.fields p.1 = some st) →
      FirstWhere (fun q : Name × STy => AList.lookup pat q.1 = none) d.fields q →
      PatRefused d pat (.missingPatternField d.name q.1)

/-- A pattern's binders are refused (`PatFresh`): a repeated binder, then one already bound. -/
inductive BindersRefused (Γ : Ctx) (pat : List (Name × Binder)) : Reason → Prop where
  | repeated {x} : FirstRepeat (patNames pat) x → BindersRefused Γ pat (.repeatedPatternBinder x)
  | bound {x} : (patNames pat).Nodup → FirstWhere (fun x => ¬ Fresh Γ x) (patNames pat) x →
      BindersRefused Γ pat (.patternBinderAlreadyBound x)

/-- The first failing obligation of a statement, at its occurrence. -/
inductive StmtRefused (evidence : Ctx → Expr → Bool) (Δ : Decls) (Γ : Ctx) : Stmt → Fault → Prop where
  | duplicate {x t e} : ¬ Fresh Γ x →
      StmtRefused evidence Δ Γ (.let_ (.name x) t e) (.binder, .duplicateBinding x)
  | named {x t e f} : Fresh Γ x → StmtExprRefused evidence Δ Γ t e f →
      StmtRefused evidence Δ Γ (.let_ (.name x) t e) f
  | wild {t e f} : StmtExprRefused evidence Δ Γ t e f → StmtRefused evidence Δ Γ (.let_ .wild t e) f
  | discard {t e Γ₁} : HasType Δ Γ.tys e t → evidence Γ e = true → Uses Δ Γ e Γ₁ →
      t.isCopy Δ = false → StmtRefused evidence Δ Γ (.let_ .wild t e) (.binder, .discardLinear t)
  | scrutinee {s pat e f} : StmtExprRefused evidence Δ Γ (.struct s) e f →
      StmtRefused evidence Δ Γ (.letStruct s pat e) f
  | unknown {s pat e Γ₁} : HasType Δ Γ.tys e (.struct s) → evidence Γ e = true → Uses Δ Γ e Γ₁ →
      findDecl Δ s = none → StmtRefused evidence Δ Γ (.letStruct s pat e) (.binder, .unknownStruct s)
  | pattern {s d pat e Γ₁ r} : HasType Δ Γ.tys e (.struct s) → evidence Γ e = true →
      Uses Δ Γ e Γ₁ → findDecl Δ s = some d → PatRefused d pat r →
      StmtRefused evidence Δ Γ (.letStruct s pat e) (.binder, r)
  | binders {s d pat e Γ₁ r} : HasType Δ Γ.tys e (.struct s) → evidence Γ e = true →
      Uses Δ Γ e Γ₁ → findDecl Δ s = some d → PatOk d pat → BindersRefused Γ₁ pat r →
      StmtRefused evidence Δ Γ (.letStruct s pat e) (.binder, r)

/-! ### Terminators -/

/-- A local fails the finishing checks: at a return a live linear local is undischarged; otherwise
a local never used. -/
def EntryRefused (Δ : Decls) (atReturn : Bool) : Var × Entry → Reason → Prop
  | (x, e), r =>
    (atReturn = true ∧ e.ty.isCopy Δ = false ∧ e.live = true ∧ r = .liveLinearBinding x) ∨
      (¬ (atReturn = true ∧ e.ty.isCopy Δ = false ∧ e.live = true) ∧ e.used = false ∧
        r = .unusedBinding x)

/-- The first local of the context, in context order, that fails the finishing checks. -/
def FinishRefused (Δ : Decls) (atReturn : Bool) (Γ : Ctx) (r : Reason) : Prop :=
  ∃ i, FirstRefused (EntryRefused Δ atReturn) Γ i r

/-- The first failing obligation of a terminator: a return's operand type, then its read, then
the finishing checks; an abort's finishing checks. -/
inductive EndRefused (Δ : Decls) (Γ : Ctx) : Terminator → Fault → Prop where
  | abort {site r} : FinishRefused Δ false Γ r → EndRefused Δ Γ (.abort site) (.operation, r)
  | retType {a f} : ExprRefused Δ Γ.tys (.atom a) (.scalar (.int .u8)) f → EndRefused Δ Γ (.ret a) f
  | retRead {a r} : HasType Δ Γ.tys (.atom a) (.scalar (.int .u8)) → ReadRefused Δ Γ a r →
      EndRefused Δ Γ (.ret a) (.operand 0, r)
  | retFinish {a Γ₁ r} : HasType Δ Γ.tys (.atom a) (.scalar (.int .u8)) → UseAtom Δ Γ a Γ₁ →
      FinishRefused Δ true Γ₁ r → EndRefused Δ Γ (.ret a) (.operation, r)

/-! ### Programs -/

/-- The declaration at `index` is the first refused one (`DeclsOk`): its name repeats an earlier
declaration's, then it is the reserved `main`, then a field repeats. -/
def DeclRefused (earlier : Decls) (index : Nat) (d : StructDecl) (r : Refusal) : Prop :=
  (d.name ∈ earlier.map StructDecl.name ∧ r = .duplicateStructName index d.name) ∨
    (d.name ∉ earlier.map StructDecl.name ∧ d.name = ⟨"main"⟩ ∧ r = .reservedStructName index d.name) ∨
    (d.name ∉ earlier.map StructDecl.name ∧ d.name ≠ ⟨"main"⟩ ∧
      ∃ f, FirstRepeat (d.fields.map Prod.fst) f ∧ r = .duplicateDeclaredField index d.name f)

/-- Declarations are refused at the first index whose declaration is refused. -/
def DeclsRefused (Δ : Decls) (r : Refusal) : Prop :=
  ∃ (i : Nat) (h : i < Δ.length), DeclsOk (Δ.take i) ∧ DeclRefused (Δ.take i) i Δ[i] r

/-- Statements admitted in turn by the judgment. -/
inductive PrefixOk (evidence : Ctx → Expr → Bool) (Δ : Decls) : Ctx → List Stmt → Ctx → Prop where
  | nil {Γ} : PrefixOk evidence Δ Γ [] Γ
  | cons {Γ Γ₁ Γ₂ s ss} : StmtOkWith evidence Δ Γ s Γ₁ → PrefixOk evidence Δ Γ₁ ss Γ₂ →
      PrefixOk evidence Δ Γ (s :: ss) Γ₂

/-- **The Core refusal a program owes under a policy.** The first refused declaration; otherwise
the earliest position `k` whose statement (or, past the last statement, the terminator) is refused
after the judgment admits every earlier statement, with the occurrence its failing obligation
names. -/
def CoreRefused (policy : ArithmeticPolicy) (p : Program) (r : Refusal) : Prop :=
  DeclsRefused p.decls r ∨
    (DeclsOk p.decls ∧ ∃ k Γ locus reason, k ≤ p.body.length ∧
      PrefixOk policy.permits p.decls [] (p.body.take k) Γ ∧
      (match p.body[k]? with
        | some s => StmtRefused policy.permits p.decls Γ s (locus, reason)
        | none => EndRefused p.decls Γ p.ending (locus, reason)) ∧
      r = .atPosition k locus reason)

#guard_msgs (drop info) in #print axioms ConcreteSpec.DeclsRefused.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Expr.atoms.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.FinishRefused.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.FirstRepeat.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.FirstWhere.eq_1

end ConcreteSpec
