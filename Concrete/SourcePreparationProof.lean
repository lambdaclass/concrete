import Concrete.Elab
import ConcreteSpec.StageInterface
import ConcreteSpec.Proofs.Basics
import ConcreteSpec.Spec.Slice0Diagnostics
import ConcreteSpec.Spec.Slice0SmallStep

namespace Concrete.ImageTheorem
open ConcreteSpec.StageInterface.SurfacePreparation (Purpose Scope)
open ConcreteSpec.Surface0 (Program Expr Binding BinderLegal checkBody)

/-- Independent, name-parametric elaboration of operands and operations. The relation
records the origin of each introduced operation and permits any fresh binder IDs. -/
inductive ElaboratesExpr (purpose : Purpose) (scope : Scope) :
    Expr → Core.Atom → List Core.Stmt → List Elab.SourceSite → Prop where
  | integer (n span) {suffix} : ConcreteSpec.Core.Slice0Rules.ExpectedTypeLiteral suffix →
      ElaboratesExpr purpose scope (.integer n suffix span) (.lit n) [] []
  | local {name span x} : scope.lookup name = some x →
      ElaboratesExpr purpose scope (.local name span) (.var x) [] []
  | add {lhs rhs site x a b left right ls rs} :
      (match rhs with | .add .. => left ≠ [] | _ => True) →
      ElaboratesExpr purpose scope lhs a left ls → ElaboratesExpr purpose scope rhs b right rs →
      ElaboratesExpr purpose scope (.add lhs rhs site) (.var x)
        (left ++ right ++ [⟨x, .add a b⟩]) (ls ++ rs ++ [⟨x, site⟩])
  | addBindLeft {lhs r₁ r₂ rsite site xl x a b right rs} :
      ElaboratesExpr purpose scope lhs a [] [] →
      ElaboratesExpr purpose scope (.add r₁ r₂ rsite) b right rs →
      ElaboratesExpr purpose scope (.add lhs (.add r₁ r₂ rsite) site) (.var x)
        (⟨xl, .atom a⟩ :: right ++ [⟨x, .add (.var xl) b⟩]) (rs ++ [⟨x, site⟩])

inductive ElaboratesBindings (purpose : Purpose) :
    Scope → List Binding → Scope → List Core.Stmt → List Elab.SourceSite → Prop where
  | nil (scope) : ElaboratesBindings purpose scope [] scope [] []
  | atom {scope binding rest final x a body sites} :
      BinderLegal (scope.map Prod.fst) binding.name →
      ElaboratesExpr purpose scope binding.rhs a [] [] →
      ElaboratesBindings purpose ((binding.name, x) :: scope) rest final body sites →
      ElaboratesBindings purpose scope (binding :: rest) final (⟨x, .atom a⟩ :: body) sites
  | operation {scope binding rest final x head tail hs ts} :
      BinderLegal (scope.map Prod.fst) binding.name →
      ElaboratesExpr purpose scope binding.rhs (.var x) head hs → head ≠ [] →
      ElaboratesBindings purpose ((binding.name, x) :: scope) rest final tail ts →
      ElaboratesBindings purpose scope (binding :: rest) final (head ++ tail) (hs ++ ts)

theorem ElaboratesBindings.headLegal {purpose} {scope : Scope} {binding : Binding}
    {rest final body sites} (h : ElaboratesBindings purpose scope (binding :: rest) final body sites) :
    BinderLegal (scope.map Prod.fst) binding.name := by
  cases h with
  | atom legal _ _ => exact legal
  | operation legal _ _ _ => exact legal

/-- Exactly one origin per addition, in evaluation order, with globally fresh binders. -/
def additionBinders (body : List Core.Stmt) : List ConcreteSpec.Var :=
  body.filterMap fun stmt => match stmt.e with
    | .atom _ => none
    | .add .. => some stmt.x

private theorem additionBinders_append (left right : List Core.Stmt) :
    additionBinders (left ++ right) = additionBinders left ++ additionBinders right :=
  List.filterMap_append

def OriginWellFormed (core : Elab.Output) : Prop :=
  (core.program.body.map (·.x)).Nodup ∧ core.sites.map (·.binding) = additionBinders core.program.body

private theorem elaboratesExpr_origins {purpose} {scope : Scope} {expr : Expr} {ret : Core.Atom}
    {body : List Core.Stmt} {sites : List Elab.SourceSite}
    (h : ElaboratesExpr purpose scope expr ret body sites) :
    sites.map (·.binding) = additionBinders body := by
  induction h with
  | integer | «local» => rfl
  | add _ _ _ ih₁ ih₂ => simp [List.map_append, additionBinders_append, ih₁, ih₂]; rfl
  | addBindLeft _ _ _ ih₂ => simp [additionBinders, List.map_append, ih₂]

private theorem elaboratesBindings_origins {purpose} {scope final : Scope} {bindings : List Binding}
    {body : List Core.Stmt} {sites : List Elab.SourceSite}
    (h : ElaboratesBindings purpose scope bindings final body sites) :
    sites.map (·.binding) = additionBinders body := by
  induction h with
  | nil => rfl
  | atom _ _ _ ih => exact ih
  | operation _ h _ _ ih =>
    simp only [List.map_append, additionBinders_append]
    rw [elaboratesExpr_origins h, ih]

/-- Fresh IDs are checked across the whole elaboration, including temporary bindings. -/
def Elaborates (purpose : Purpose) (ast : Program) (core : Elab.Output) : Prop :=
  ast.name = "main" ∧ (core.program.body.map (·.x)).Nodup ∧
  ∃ bindings expr scope body tail sites origins,
    checkBody ast.body = .ok (bindings, expr) ∧
    ElaboratesBindings purpose [] bindings scope body sites ∧
    ElaboratesExpr purpose scope expr core.program.ret tail origins ∧
    core.program.body = body ++ tail ∧ core.sites = sites ++ origins

theorem Elaborates.originWellFormed {purpose} {ast : Program} {core : Elab.Output}
    (h : Elaborates purpose ast core) : OriginWellFormed core := by
  obtain ⟨_, fresh, _, _, _, _, _, _, _, _, bindings, expr, body, sites⟩ := h
  refine ⟨fresh, ?_⟩
  rw [body, sites, List.map_append, additionBinders_append]
  rw [elaboratesBindings_origins bindings, elaboratesExpr_origins expr]

end Concrete.ImageTheorem

namespace ConcreteSpec.StageInterface.SurfacePreparation
-- Recover the sealed workers by their defining equations. Lean infers each
-- witness by definitional equality with the frozen implementation. This uses
-- ordinary terms and leaves the workers private in their defining module.
private def bodyWorker :
    { lower : Scope → State → Surface0.Span → List Surface0.Statement → Except RefusalCause EarlyProgram //
      ∀ ast : Surface0.Program, prepareSurface0 ast =
        (do
          letI : Decidable (Core.Slice0Rules.EntryName ast.name) :=
            inferInstanceAs (Decidable (ast.name = "main"))
          unless Core.Slice0Rules.EntryName ast.name do
            throw (.surface (.unexpectedEntry ast.nameSpan))
          lower [] {} ast.closeBrace ast.body) } :=
  ⟨_, fun ast => prepareSurface0_eq_reference ast .admission⟩

private abbrev lowerBody := bodyWorker.1

private def expressionWorker :
    { workers : (Scope → State → Surface0.Expr → Except RefusalCause (Rhs × State)) ×
        (Surface0.Span → List Surface0.Statement → (Rhs × State) → Except RefusalCause EarlyProgram) //
        ∀ scope s close e span rest,
          lowerBody scope s close (.ret e span :: rest) =
            (workers.1 scope s e >>= workers.2 span rest) } :=
  ⟨⟨_, _⟩, fun _ _ _ _ _ _ => rfl⟩

private abbrev lowerExpr := expressionWorker.1.1

private def allocated : State → Nat
  | ⟨next, _⟩ => next

private def emitted : State → List LocatedBinding
  | ⟨_, bindings⟩ => bindings

open Slice0Source (Fault)
open ConcreteSpec.Core (AList ConstructName SiteId)

private def row (rhs : Rhs) (x : Var) (decl : Option Surface0.Span)
    (name : ConstructName) : LocatedBinding :=
  match rhs with
  | .atom a => ⟨⟨x, .atom a.atom⟩, a.span, decl.getD a.span, (), name⟩
  | .add a b site => ⟨⟨x, .add a.atom b.atom⟩, site, decl.getD site, (a.span, b.span), name⟩

private def emit (rhs : Rhs) (s : State)
    (decl : Option Surface0.Span) (name : ConstructName) : (Var × Surface0.Span) × State :=
  let x : Var := ⟨allocated s⟩
  let b := row rhs x decl name
  ((x, b.operationSpan), ⟨allocated s + 1, b :: emitted s⟩)

private def atomize (rhs : Rhs) (s : State) : LocatedAtom × State :=
  match rhs with
  | .atom a => (a, s)
  | .add .. =>
    let ((x, site), t) := emit rhs s none (.unnamed none)
    (⟨.var x, site⟩, t)

private abbrev Values := List (Var × Int)

section Report
variable {F : Type} (report : Nat → Fault → F)

private def readWith (env : Values) : Slice0.Atom → Except F Int
  | .lit n => .ok n
  | .var x =>
    match AList.lookup env x with
    | some value => .ok value
    | none => .error (report 0 (.stuck .unbound))

private def evalRhsWith (position : Nat) (env : Values) : Rhs → Except F Int
  | .atom a => readWith report env a.atom
  | .add a b site => do
    let lhs ← readWith report env a.atom
    let rhs ← readWith report env b.atom
    (Slice0Source.add site lhs rhs).mapError (report position)

private def evalBindingWith (env : Values) (b : LocatedBinding) : Except F Values := do
  let value ← match b.statement.e with
    | .atom a => readWith report env a
    | .add a c =>
      evalRhsWith report b.statement.x.id env (.add ⟨a, b.operationSpan⟩ ⟨c, b.operationSpan⟩ b.operationSpan)
  return (b.statement.x, value) :: env

/-- Execute the bindings already emitted, oldest first. -/
private def evalPrefixWith : List LocatedBinding → Except F Values
  | [] => .ok []
  | b :: rest => evalPrefixWith rest >>= fun env => evalBindingWith report env b

private def stateValuesWith (s : State) := evalPrefixWith report (emitted s)

private def ScopeBelow (scope : Scope) (next : Nat) : Prop :=
  ∀ name x, scope.lookup name = some x → x.id < next

private def Resolves (scope : Scope) (src : Slice0Source.Env) (env : Values) (next : Nat) : Prop :=
  ∀ name x, scope.lookup name = some x →
    x.id < next ∧ AList.lookup env x = src.lookup name

private def Available (limit : Nat) : Slice0.Atom → Prop
  | .lit _ => True
  | .var x => x.id < limit

private def RhsAvailable (limit : Nat) : Rhs → Prop
  | .atom a => Available limit a.atom
  | .add a b _ => Available limit a.atom ∧ Available limit b.atom

/-- Values already allocated are unchanged by fresh bindings. -/
private def Preserves (limit : Nat) (old new : Values) : Prop :=
  ∀ x : Var, x.id < limit → AList.lookup new x = AList.lookup old x

private theorem Preserves.read_eq {limit old new} (h : Preserves limit old new)
    {a : Slice0.Atom} (ha : Available limit a) : readWith report new a = readWith report old a := by
  cases a with
  | lit => rfl
  | var x => simp only [readWith, h x ha]

private theorem Resolves.advance {scope src old new n m}
    (h : Resolves scope src old n) (advance : n ≤ m) (preserve : Preserves n old new) :
    Resolves scope src new m := by
  intro name x lookup
  obtain ⟨below, value⟩ := h name x lookup
  exact ⟨Nat.lt_of_lt_of_le below advance, (preserve x below).trans value⟩

private def Populated (limit : Nat) (env : Values) : Prop :=
  ∀ x : Var, x.id < limit → ∃ v, AList.lookup env x = some v

private theorem Available.read_ok {limit env atom}
    (available : Available limit atom) (full : Populated limit env) :
    ∃ v, readWith report env atom = .ok v := by
  cases atom with
  | lit n => exact ⟨n, rfl⟩
  | var x =>
    obtain ⟨v, hv⟩ := full x available
    exact ⟨v, by simp only [readWith, hv]⟩

/-- Extending a preparation state propagates any earlier fault and preserves
reads below its incoming allocation frontier on success. -/
private structure AdvancesWith (s t : State) : Prop where
  next : allocated s ≤ allocated t
  fault : ∀ err, stateValuesWith report s = .error err → stateValuesWith report t = .error err
  preserve : ∀ old new, stateValuesWith report s = .ok old → stateValuesWith report t = .ok new →
    Preserves (allocated s) old new

  populated : ∀ old new, stateValuesWith report s = .ok old → stateValuesWith report t = .ok new →
    Populated (allocated s) old → Populated (allocated t) new


private theorem AdvancesWith.refl (s : State) : AdvancesWith report s s :=
  ⟨Nat.le_refl _, fun _ h => h, fun _ _ a b => by
    cases a.symm.trans b
    intro _ _
    rfl, fun _ _ a b => by
      cases a.symm.trans b
      exact id⟩

private theorem AdvancesWith.trans {report : Nat → Fault → F} {s t u : State} (a : AdvancesWith report s t) (b : AdvancesWith report t u) :
    AdvancesWith report s u := by
  have intermediate : ∀ new, stateValuesWith report u = .ok new → ∃ mid, stateValuesWith report t = .ok mid := by
    intro new h
    cases ht : stateValuesWith report t with
    | error err => rw [b.fault err ht] at h; cases h
    | ok mid => exact ⟨mid, rfl⟩
  refine ⟨Nat.le_trans a.next b.next, fun err h => b.fault err (a.fault err h), ?_, ?_⟩
  · intro old new hs hu x hx
    obtain ⟨mid, ht⟩ := intermediate new hu
    exact (b.preserve mid new ht hu x (Nat.lt_of_lt_of_le hx a.next)).trans
      (a.preserve old mid hs ht x hx)
  · intro old new hs hu full
    obtain ⟨mid, ht⟩ := intermediate new hu
    exact b.populated mid new ht hu (a.populated old mid hs ht full)

private theorem lookup_fresh {n : Nat} {x : Var} (h : x.id < n) :
    (⟨n⟩ : Var) ≠ x :=
  fun eq => (Nat.ne_of_lt h) (congrArg Var.id eq).symm

private theorem emit_values (rhs : Rhs) (s : State) (decl : Option Surface0.Span)
    (name : ConstructName) :
    stateValuesWith report (emit rhs s decl name).2 =
      (do let env ← stateValuesWith report s
          let value ← evalRhsWith report (allocated s) env rhs
          return (⟨allocated s⟩, value) :: env) := by
  cases rhs <;> rfl

private theorem emit_next (rhs : Rhs) (s : State) (decl : Option Surface0.Span)
    (name : ConstructName) :
    allocated (emit rhs s decl name).2 = allocated s + 1 := by
  cases rhs <;> rfl

private theorem emit_id (rhs : Rhs) (s : State) (decl : Option Surface0.Span)
    (name : ConstructName) :
    (emit rhs s decl name).1.1 = ⟨allocated s⟩ := by
  cases rhs <;> rfl

private theorem emit_advances (rhs : Rhs) (s : State) (decl : Option Surface0.Span)
    (name : ConstructName) : AdvancesWith report s (emit rhs s decl name).2 := by
  have shape : ∀ old new, stateValuesWith report s = .ok old →
      stateValuesWith report (emit rhs s decl name).2 = .ok new →
      ∃ value, new = (⟨allocated s⟩, value) :: old := by
    intro old new hs ht
    rw [emit_values report] at ht
    cases he : evalRhsWith report (allocated s) old rhs with
    | error err => simp [hs, he, Bind.bind, Except.bind] at ht
    | ok value =>
      simp [hs, he, Bind.bind, Except.bind, Pure.pure, Except.pure] at ht
      exact ⟨value, ht.symm⟩
  refine ⟨by rw [emit_next]; exact Nat.le_succ _, ?_, ?_, ?_⟩
  · intro err h
    simp [emit_values report, h, Bind.bind, Except.bind]
  · intro old new hs ht x hx
    obtain ⟨value, rfl⟩ := shape old new hs ht
    simp [AList.lookup, lookup_fresh hx]
  · intro old new hs ht full x hx
    rw [emit_next] at hx
    obtain ⟨value, rfl⟩ := shape old new hs ht
    by_cases same : (⟨allocated s⟩ : Var) = x
    · exact ⟨value, by simp [AList.lookup, same]⟩
    · have below : x.id < allocated s := by
        have different : x.id ≠ allocated s := by
          intro he
          apply same
          cases x
          simp_all
        omega
      obtain ⟨v, hv⟩ := full x below
      exact ⟨v, by simp [AList.lookup, same, hv]⟩

private def force (rhs : Rhs) (s : State) : LocatedAtom × State :=
  let ((x, site), t) := emit rhs s none (.unnamed none)
  (⟨.var x, site⟩, t)

private def lowerLeft (rhs : Rhs) (s : State) : Surface0.Expr → LocatedAtom × State
  | .add .. => force rhs s
  | .integer .. | .local .. => atomize rhs s

private def pendingWith (s : State) (rhs : Rhs) : Except F Int :=
  stateValuesWith report s >>= fun env => evalRhsWith report (allocated s) env rhs

private theorem force_correct (rhs : Rhs) (s : State) :
    AdvancesWith report s (force rhs s).2 ∧
      Available (allocated (force rhs s).2) (force rhs s).1.atom ∧
      pendingWith report (force rhs s).2 (.atom (force rhs s).1) = pendingWith report s rhs := by
  refine ⟨emit_advances report .., ?_, ?_⟩
  · simp [force, Available, emit_id, emit_next]
  · simp only [pendingWith, force, emit_values report, emit_id]
    cases h : stateValuesWith report s with
    | error => rfl
    | ok env =>
      simp only [Bind.bind, Except.bind]
      cases he : evalRhsWith report (allocated s) env rhs with
      | error => rfl
      | ok value =>
        change readWith report ((⟨allocated s⟩, value) :: env) (.var ⟨allocated s⟩) = .ok value
        simp [readWith, AList.lookup]

private theorem atomize_correct (rhs : Rhs) (s : State)
    (available : RhsAvailable (allocated s) rhs) :
    AdvancesWith report s (atomize rhs s).2 ∧
      Available (allocated (atomize rhs s).2) (atomize rhs s).1.atom ∧
      pendingWith report (atomize rhs s).2 (.atom (atomize rhs s).1) = pendingWith report s rhs := by
  cases rhs with
  | atom a => exact ⟨AdvancesWith.refl report _, available, rfl⟩
  | add l r site => exact force_correct report (.add l r site) s

private theorem lowerLeft_correct (rhs : Rhs) (s : State) (right : Surface0.Expr)
    (available : RhsAvailable (allocated s) rhs) :
    AdvancesWith report s (lowerLeft rhs s right).2 ∧
      Available (allocated (lowerLeft rhs s right).2) (lowerLeft rhs s right).1.atom ∧
      pendingWith report (lowerLeft rhs s right).2 (.atom (lowerLeft rhs s right).1) = pendingWith report s rhs := by
  cases right with
  | add => exact force_correct report rhs s
  | integer | «local» => exact atomize_correct report rhs s available


private theorem pending_add {s t : State} {a b : LocatedAtom} (site : Surface0.Span)
    (advance : AdvancesWith report s t) (ha : Available (allocated s) a.atom)
    (full : ∀ env, stateValuesWith report s = .ok env → Populated (allocated s) env) :
    pendingWith report t (.add a b site) =
      (do let lhs ← pendingWith report s (.atom a)
          let rhs ← pendingWith report t (.atom b)
          (Slice0Source.add site lhs rhs).mapError (report (allocated t))) := by
  cases hs : stateValuesWith report s with
  | error err =>
    have ht := advance.fault err hs
    simp only [pendingWith, hs, ht]
    rfl
  | ok old =>
    obtain ⟨lhs, hl⟩ := ha.read_ok report (full old hs)
    cases ht : stateValuesWith report t with
    | error err =>
      simp only [pendingWith, hs, ht, Bind.bind, Except.bind, evalRhsWith, hl]
    | ok new =>
      have same := (advance.preserve old new hs ht).read_eq report ha
      simp only [pendingWith, hs, ht, Bind.bind, Except.bind, evalRhsWith, same, hl]

private theorem lower_add (scope : Scope) (s : State) (left right : Surface0.Expr)
    (site : Surface0.Span) :
    lowerExpr scope s (.add left right site) =
      (do let (lhs, s₁) ← lowerExpr scope s left
          let (a, s₂) := lowerLeft lhs s₁ right
          let (rhs, s₃) ← lowerExpr scope s₂ right
          let (b, s₄) := atomize rhs s₃
          return (.add a b site, s₄)) := by
  cases right <;> rfl

private def rhsCompound : Rhs → Bool
  | .atom _ => false
  | .add .. => true

private theorem atomize_slots (rhs : Rhs) (s : State) :
    allocated (atomize rhs s).2 = allocated s + (if rhsCompound rhs then 1 else 0) := by
  cases rhs <;> rfl

private theorem left_slots (rhs : Rhs) (s : State) (right : Surface0.Expr) :
    allocated (lowerLeft rhs s right).2 = allocated s +
      (if rhsCompound rhs || Slice0Source.compound right then 1 else 0) := by
  cases right <;> cases rhs <;> rfl

private def Packed : Nat → List LocatedBinding → Prop
  | _, [] => True
  | n, b :: rest => b.statement.x.id = n ∧ Packed (n + 1) rest

private def StatePacked (s : State) : Prop :=
  allocated s = (emitted s).length ∧ Packed 0 (emitted s).reverse

private theorem packed_append (bs : List LocatedBinding) (n : Nat) (b : LocatedBinding)
    (packed : Packed n bs) (index : b.statement.x.id = n + bs.length) :
    Packed n (bs ++ [b]) := by
  induction bs generalizing n with
  | nil => exact ⟨index, trivial⟩
  | cons a rest ih =>
    exact ⟨packed.1, ih (n + 1) packed.2 (by simp only [List.length_cons] at index; omega)⟩

private theorem emit_packed (rhs : Rhs) (s : State) (decl : Option Surface0.Span)
    (name : ConstructName) (packed : StatePacked s) : StatePacked (emit rhs s decl name).2 := by
  have id : (row rhs ⟨allocated s⟩ decl name).statement.x.id = allocated s := by
    cases rhs <;> rfl
  change allocated s + 1 = (row rhs ⟨allocated s⟩ decl name :: emitted s).length ∧
    Packed 0 (row rhs ⟨allocated s⟩ decl name :: emitted s).reverse
  refine ⟨congrArg (· + 1) packed.1, ?_⟩
  rw [List.reverse_cons]
  apply packed_append _ _ _ packed.2
  rw [id, Nat.zero_add, List.length_reverse]
  exact packed.1

private theorem atomize_packed (rhs : Rhs) (s : State) (packed : StatePacked s) :
    StatePacked (atomize rhs s).2 := by
  cases rhs with
  | atom => exact packed
  | add => exact emit_packed _ _ _ _ packed

private theorem left_packed (rhs : Rhs) (s : State) (right : Surface0.Expr)
    (packed : StatePacked s) : StatePacked (lowerLeft rhs s right).2 := by
  cases right with
  | add => exact emit_packed _ _ _ _ packed
  | integer | «local» => exact atomize_packed _ _ packed

private theorem lowerExpr_slots (scope : Scope) (expr : Surface0.Expr) (s : State)
    {rhs : Rhs} {t : State} (lowered : lowerExpr scope s expr = .ok (rhs, t)) :
    rhsCompound rhs = Slice0Source.compound expr ∧
    allocated t + (if rhsCompound rhs then 1 else 0) =
      allocated s + Slice0Source.operandSlots expr ∧
    (StatePacked s → StatePacked t) := by
  induction expr generalizing s rhs t with
  | integer n suffix site =>
    letI : Decidable (Core.Slice0Rules.ExpectedTypeLiteral suffix) :=
      inferInstanceAs (Decidable (suffix = none))
    change (if _ then _ else _) = _ at lowered
    split at lowered <;> cases lowered
    exact ⟨rfl, rfl, id⟩
  | «local» name span =>
    change (match scope.lookup name with | some _ => _ | none => _) = _ at lowered
    split at lowered <;> cases lowered
    exact ⟨rfl, rfl, id⟩
  | add left right site ihLeft ihRight =>
    rw [lower_add] at lowered
    cases hl : lowerExpr scope s left with
    | error => simp [hl, Bind.bind, Except.bind] at lowered
    | ok leftResult =>
      obtain ⟨lhs, mid⟩ := leftResult
      simp only [hl, Bind.bind, Except.bind] at lowered
      let l := lowerLeft lhs mid right
      change (lowerExpr scope l.2 right >>= _) = _ at lowered
      cases hr : lowerExpr scope l.2 right with
      | error => simp [hr, Bind.bind, Except.bind] at lowered
      | ok rightResult =>
        obtain ⟨r, last⟩ := rightResult
        simp only [hr, Bind.bind, Except.bind, Pure.pure, Except.pure,
          Except.ok.injEq, Prod.mk.injEq] at lowered
        obtain ⟨rfl, rfl⟩ := lowered
        obtain ⟨cl, sl, pl⟩ := ihLeft s hl
        obtain ⟨_, sr, pr⟩ := ihRight l.2 hr
        refine ⟨rfl, ?_, fun packed =>
          atomize_packed _ _ (pr (left_packed _ _ _ (pl packed)))⟩
        change allocated (atomize r last).2 + 1 = _
        rw [atomize_slots, sr]
        change allocated (lowerLeft lhs mid right).2 + Slice0Source.operandSlots right + 1 = _
        rw [left_slots, cl]
        cases hleft : Slice0Source.compound left <;> cases hright : Slice0Source.compound right <;>
          simp_all only [Slice0Source.operandSlots, Bool.false_or, Bool.true_or, Bool.not_true,
            Bool.not_false, Bool.true_and, Bool.false_and, Bool.false_eq_true, ↓reduceIte] <;> omega

private theorem lowerLeft_position (scope : Scope) (left right : Surface0.Expr)
    (s : State) {rhs : Rhs} {t : State} (lowered : lowerExpr scope s left = .ok (rhs, t)) :
    allocated (lowerLeft rhs t right).2 = allocated s + Slice0Source.leftSlots left right := by
  obtain ⟨shape, slots, _⟩ := lowerExpr_slots scope left s lowered
  rw [left_slots, shape, Slice0Source.leftSlots]
  rw [shape] at slots
  cases hleft : Slice0Source.compound left <;> cases hright : Slice0Source.compound right <;> simp_all <;> omega

private theorem expr_correct (scope : Scope) (src : Slice0Source.Env)
    (e : Surface0.Expr) (s : State) {rhs : Rhs} {t : State}
    (below : ScopeBelow scope (allocated s))
    (lowered : lowerExpr scope s e = .ok (rhs, t)) :
    AdvancesWith report s t ∧ RhsAvailable (allocated t) rhs ∧
    (∀ old, stateValuesWith report s = .ok old → Resolves scope src old (allocated s) →
      Populated (allocated s) old → pendingWith report t rhs = Slice0Source.evalExprWith report src (allocated s) e) := by
  induction e generalizing s rhs t with
  | integer n suffix site =>
    letI : Decidable (Core.Slice0Rules.ExpectedTypeLiteral suffix) :=
      inferInstanceAs (Decidable (suffix = none))
    change (if _ then _ else _) = _ at lowered
    split at lowered
    · cases lowered
    · cases lowered
      exact ⟨AdvancesWith.refl report _, trivial, fun _ h _ _ => by simp [pendingWith, h, evalRhsWith, readWith,
        Slice0Source.evalExprWith, Bind.bind, Except.bind]⟩
  | «local» name site =>
    change (match scope.lookup name with | some _ => _ | none => _) = _ at lowered
    split at lowered
    · rename_i x lookup
      cases lowered
      refine ⟨AdvancesWith.refl report _, ?_, ?_⟩
      · exact below name x lookup
      · intro old hs resolves _
        have same := (resolves name x lookup).2
        simp [pendingWith, hs, evalRhsWith, readWith, Slice0Source.evalExprWith, same, Bind.bind, Except.bind] <;> rfl
    · cases lowered
  | add left right site ihLeft ihRight =>
    rw [lower_add] at lowered
    cases hl : lowerExpr scope s left with
    | error err => simp [hl, Bind.bind, Except.bind] at lowered
    | ok leftResult =>
      obtain ⟨lhs, s₁⟩ := leftResult
      simp only [hl, Bind.bind, Except.bind] at lowered
      let l := lowerLeft lhs s₁ right
      change (lowerExpr scope l.2 right >>= _) = _ at lowered
      cases hr : lowerExpr scope l.2 right with
      | error err => simp [hr, Bind.bind, Except.bind] at lowered
      | ok rightResult =>
        obtain ⟨rightRhs, s₃⟩ := rightResult
        simp only [hr, Bind.bind, Except.bind, Pure.pure, Except.pure,
          Except.ok.injEq, Prod.mk.injEq] at lowered
        obtain ⟨rfl, rfl⟩ := lowered
        obtain ⟨adv₁, avail₁, correct₁⟩ := ihLeft s below hl
        obtain ⟨adv₂, avail₂, correct₂⟩ := lowerLeft_correct report lhs s₁ right avail₁
        obtain ⟨adv₃, avail₃, correct₃⟩ := ihRight l.2 (fun name x h =>
          Nat.lt_of_lt_of_le (below name x h) (Nat.le_trans adv₁.next adv₂.next)) hr
        obtain ⟨adv₄, avail₄, correct₄⟩ := atomize_correct report rightRhs s₃ avail₃
        change Available (allocated l.2) l.1.atom at avail₂
        change pendingWith report l.2 (.atom l.1) = _ at correct₂
        let advLeft := adv₁.trans adv₂
        let advRight := adv₃.trans adv₄
        refine ⟨advLeft.trans advRight, ⟨?_, avail₄⟩, ?_⟩
        · cases ha : l.1.atom with
          | lit => trivial
          | var x =>
            change x.id < allocated (atomize rightRhs s₃).2
            apply Nat.lt_of_lt_of_le _ advRight.next
            simpa only [ha, Available] using avail₂
        · intro old hs resolves full
          have leftValue := correct₂.trans (correct₁ old hs resolves full)
          rw [pending_add report site advRight avail₂ (fun mid hm => advLeft.populated old mid hs hm full)]
          rw [leftValue, correct₄]
          simp only [Slice0Source.evalExprWith]
          cases hm : stateValuesWith report l.2 with
          | error err =>
            have bad : Slice0Source.evalExprWith report src (allocated s) left = .error err := by
              rw [← leftValue]
              unfold pendingWith
              rw [hm]
              rfl
            rw [bad]
            rfl
          | ok mid =>
            rw [correct₃ mid hm (resolves.advance advLeft.next (advLeft.preserve old mid hs hm))
              (advLeft.populated old mid hs hm full)]
            have leftPos := lowerLeft_position scope left right s hl
            have rightPos := (lowerExpr_slots scope right l.2 hr).2.1
            rw [atomize_slots, rightPos]
            exact congrArg (fun n => do
              let a ← Slice0Source.evalExprWith report src (allocated s) left
              let b ← Slice0Source.evalExprWith report src n right
              (Slice0Source.add site a b).mapError (report (n + Slice0Source.operandSlots right))) leftPos


/-- Execute the exact prepared bindings. A failure uses the operation span of
the first Core binding that traps. -/
def runLocatedWith (p : EarlyProgram) : Except F Int :=
  evalPrefixWith report p.bindings.reverse >>= fun env => readWith report env p.ret

private theorem emit_resolves {scope : Scope} {src : Slice0Source.Env} {old : Values}
    {s : State} (rhs : Rhs) (binding : Surface0.Binding)
    (resolves : Resolves scope src old (allocated s))
    (v : Int) :
    let issued := emit rhs s (some binding.span) (.named ⟨binding.name⟩)
    Resolves ((binding.name, issued.1.1) :: scope) ((binding.name, v) :: src)
      ((⟨allocated s⟩, v) :: old) (allocated issued.2) := by
  dsimp only
  rw [emit_id, emit_next]
  intro name x h
  by_cases same : binding.name = name
  · subst name
    simp [List.lookup] at h
    subst x
    simp [AList.lookup, List.lookup]
  · have other : name ≠ binding.name := Ne.symm same
    have test : (name == binding.name) = false := beq_eq_false_iff_ne.mpr other
    simp only [List.lookup, test] at h ⊢
    obtain ⟨below, lookup⟩ := resolves name x h
    exact ⟨Nat.lt_succ_of_lt below, by simp [AList.lookup, lookup_fresh below, lookup]⟩

private theorem emit_scopeBelow {scope : Scope} {s : State}
    (below : ScopeBelow scope (allocated s)) (rhs : Rhs) (binding : Surface0.Binding) :
    let issued := emit rhs s (some binding.span) (.named ⟨binding.name⟩)
    ScopeBelow ((binding.name, issued.1.1) :: scope) (allocated issued.2) := by
  dsimp only
  rw [emit_id, emit_next]
  intro name x h
  by_cases same : binding.name = name
  · subst name
    simp [List.lookup] at h
    subst x
    exact Nat.lt_succ_self _
  · have other : name ≠ binding.name := Ne.symm same
    have test : (name == binding.name) = false := beq_eq_false_iff_ne.mpr other
    simp only [List.lookup, test] at h
    exact Nat.lt_succ_of_lt (below name x h)

private theorem lower_bind (scope : Scope) (s : State) (close : Surface0.Span)
    (b : Surface0.Binding) (span : Surface0.Span) (rest : List Surface0.Statement) :
    lowerBody scope s close (.bind b span :: rest) =
      (do
        letI : Decidable (Core.Slice0Rules.NamedBinding b.name) :=
          inferInstanceAs (Decidable (b.name ≠ "_"))
        unless Core.Slice0Rules.NamedBinding b.name do
          throw (.surface (.wildcard b.span))
        if b.name ∈ scope.map Prod.fst then
          throw (.surface (.duplicateBinder b.name b.span))
        letI : Decidable (Core.Slice0Rules.UnreservedLocal b.name) :=
          inferInstanceAs (Decidable (Surface0.UnreservedLocalName b.name))
        unless Core.Slice0Rules.UnreservedLocal b.name do
          throw (.surface (.reservedBinder b.name b.span))
        let (rhs, t) ← lowerExpr scope s b.rhs
        let ((x, _), t) := emit rhs t (some b.span) (.named ⟨b.name⟩)
        lowerBody ((b.name, x) :: scope) t close rest) := rfl

private theorem lower_ret (scope : Scope) (s : State) (close : Surface0.Span)
    (e : Surface0.Expr) (span : Surface0.Span) (rest : List Surface0.Statement) :
    lowerBody scope s close (.ret e span :: rest) =
      (do
        let (rhs, t) ← lowerExpr scope s e
        let (ret, t) := atomize rhs t
        if let next :: _ := rest then
          throw (.surface (.unreachable next.span))
        return ⟨(emitted t).reverse, ret.atom, span, ret.span⟩) := rfl

private theorem lower_bind_success {scope : Scope} {s : State} {close : Surface0.Span}
    {b : Surface0.Binding} {span : Surface0.Span} {rest : List Surface0.Statement} {p : EarlyProgram}
    (lowered : lowerBody scope s close (.bind b span :: rest) = .ok p) :
    Surface0.BinderLegal (scope.map Prod.fst) b.name ∧
      ∃ rhs t, lowerExpr scope s b.rhs = .ok (rhs, t) ∧
        let issued := emit rhs t (some b.span) (.named ⟨b.name⟩)
        lowerBody ((b.name, issued.1.1) :: scope) issued.2 close rest = .ok p := by
  rw [lower_bind] at lowered
  by_cases named : Core.Slice0Rules.NamedBinding b.name
  case neg => simp [named, Bind.bind, Except.bind, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at lowered
  simp only [named, ↓reduceIte, Pure.pure, Except.pure, Bind.bind, Except.bind] at lowered
  by_cases duplicate : b.name ∈ scope.map Prod.fst
  case pos => simp [duplicate, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at lowered
  simp only [duplicate, ↓reduceIte] at lowered
  by_cases unreserved : Core.Slice0Rules.UnreservedLocal b.name
  case neg => simp [unreserved, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at lowered
  simp only [unreserved, ↓reduceIte] at lowered
  cases he : lowerExpr scope s b.rhs with
  | error => simp [he] at lowered
  | ok result =>
    obtain ⟨rhs, t⟩ := result
    simp only [he] at lowered
    exact ⟨⟨named, unreserved, duplicate⟩, rhs, t, rfl, lowered⟩

private theorem body_correct (scope : Scope) (src : Slice0Source.Env)
    (s : State) (close : Surface0.Span) (body : List Surface0.Statement) {p : EarlyProgram}
    (below : ScopeBelow scope (allocated s))
    (lowered : lowerBody scope s close body = .ok p)
    (resolves : ∀ old, stateValuesWith report s = .ok old → Resolves scope src old (allocated s))
    (full : ∀ old, stateValuesWith report s = .ok old → Populated (allocated s) old) :
    runLocatedWith report p = (stateValuesWith report s >>= fun _ => Slice0Source.evalBodyWith report src (allocated s) body) := by
  induction body generalizing scope src s with
  | nil => cases lowered
  | cons stmt rest ih =>
    cases stmt with
    | bind binding span =>
      obtain ⟨_, rhs, t, he, tail⟩ := lower_bind_success lowered
      let issued := emit rhs t (some binding.span) (.named ⟨binding.name⟩)
      obtain ⟨advance, _, correct⟩ := expr_correct report scope src binding.rhs s below he
      have b₁ : ScopeBelow scope (allocated t) :=
        fun name x h => Nat.lt_of_lt_of_le (below name x h) advance.next
      have b₂ := emit_scopeBelow b₁ rhs binding
      have executed : stateValuesWith report issued.2 =
          (do let env ← stateValuesWith report t
              let value ← evalRhsWith report (allocated t) env rhs
              return (⟨allocated t⟩, value) :: env) :=
        emit_values report rhs t _ _
      cases hs : stateValuesWith report s with
      | error err =>
        have ht := advance.fault err hs
        have hi : stateValuesWith report issued.2 = .error err := by rw [executed, ht]; rfl
        rw [ih ((binding.name, issued.1.1) :: scope) src issued.2 b₂ tail
          (by intro old h; rw [hi] at h; cases h)
          (by intro old h; rw [hi] at h; cases h), hi]
        rfl
      | ok old =>
        have value := correct old hs (resolves old hs) (full old hs)
        cases ht : stateValuesWith report t with
        | error err =>
          have hi : stateValuesWith report issued.2 = .error err := by rw [executed, ht]; rfl
          have bad : Slice0Source.evalExprWith report src (allocated s) binding.rhs = .error err := by
            rw [← value, pendingWith, ht]; rfl
          rw [ih ((binding.name, issued.1.1) :: scope) src issued.2 b₂ tail
            (by intro env h; rw [hi] at h; cases h)
            (by intro env h; rw [hi] at h; cases h), hi]
          simp only [Slice0Source.evalBodyWith, Bind.bind, Except.bind, bad]
        | ok env =>
          have rel := (resolves old hs).advance advance.next (advance.preserve old env hs ht)
          cases hv : evalRhsWith report (allocated t) env rhs with
          | error err =>
            have hi : stateValuesWith report issued.2 = .error err := by
              rw [executed, ht]; change (evalRhsWith report (allocated t) env rhs >>= _) = _; rw [hv]; rfl
            have bad : Slice0Source.evalExprWith report src (allocated s) binding.rhs = .error err := by
              rw [← value, pendingWith, ht]; exact hv
            rw [ih ((binding.name, issued.1.1) :: scope) src issued.2 b₂ tail
              (by intro new h; rw [hi] at h; cases h)
              (by intro new h; rw [hi] at h; cases h), hi]
            simp only [Slice0Source.evalBodyWith, Bind.bind, Except.bind, bad]
          | ok v =>
            have hi : stateValuesWith report issued.2 = .ok ((⟨allocated t⟩, v) :: env) := by
              rw [executed, ht]; change (evalRhsWith report (allocated t) env rhs >>= _) = _; rw [hv]; rfl
            have good : Slice0Source.evalExprWith report src (allocated s) binding.rhs = .ok v := by
              rw [← value, pendingWith, ht]; exact hv
            rw [ih ((binding.name, issued.1.1) :: scope) ((binding.name, v) :: src) issued.2 b₂ tail
              (by intro new h; rw [hi] at h; cases h; exact emit_resolves rhs binding rel v)
              (fun new h => (advance.trans (emit_advances report rhs t _ _)).populated old new hs h (full old hs)),
              hi]
            simp only [Slice0Source.evalBodyWith, Bind.bind, Except.bind, good]
            have ⟨shape, slots, _⟩ := lowerExpr_slots scope binding.rhs s he
            have position : allocated issued.2 = allocated s + Slice0Source.bindingSlots binding.rhs := by
              change allocated (emit rhs t _ _).2 = _
              rw [emit_next, Slice0Source.bindingSlots]
              rw [shape] at slots
              cases hb : Slice0Source.compound binding.rhs <;>
                simp only [hb, Bool.false_eq_true, ↓reduceIte] at slots ⊢
              · rw [show Slice0Source.operandSlots binding.rhs = 0 by
                  cases he : binding.rhs <;> simp_all [Slice0Source.compound, Slice0Source.operandSlots]] at slots
                omega
              · omega
            rw [position]
    | ret expr span =>
      rw [lower_ret] at lowered
      cases he : lowerExpr scope s expr with
      | error err => simp [he, Bind.bind, Except.bind] at lowered
      | ok result =>
        obtain ⟨rhs, t⟩ := result
        simp only [he, Bind.bind, Except.bind] at lowered
        cases rest with
        | cons next rest => cases lowered
        | nil =>
          simp only [Pure.pure, Except.pure, Except.ok.injEq] at lowered
          subst p
          obtain ⟨advance, available, correct⟩ := expr_correct report scope src expr s below he
          obtain ⟨_, _, atom⟩ := atomize_correct report rhs t available
          simp only [runLocatedWith, List.reverse_reverse]
          change pendingWith report (atomize rhs t).2 (.atom (atomize rhs t).1) = _
          rw [atom]
          cases hs : stateValuesWith report s with
          | error err =>
            rw [pendingWith, advance.fault err hs]
            rfl
          | ok env =>
            exact correct env hs (resolves env hs) (full env hs)

private theorem body_packed (scope : Scope) (s : State) (close : Surface0.Span)
    (body : List Surface0.Statement) {p : EarlyProgram}
    (lowered : lowerBody scope s close body = .ok p) (packed : StatePacked s) :
    Packed 0 p.bindings := by
  induction body generalizing scope s with
  | nil => cases lowered
  | cons stmt rest ih =>
    cases stmt with
    | bind binding span =>
      obtain ⟨_, rhs, t, he, tail⟩ := lower_bind_success lowered
      exact ih _ _ tail (emit_packed rhs t _ _ ((lowerExpr_slots scope binding.rhs s he).2.2 packed))
    | ret expr span =>
      rw [lower_ret] at lowered
      cases he : lowerExpr scope s expr with
      | error => simp [he, Bind.bind, Except.bind] at lowered
      | ok result =>
        obtain ⟨rhs, t⟩ := result
        simp only [he, Bind.bind, Except.bind] at lowered
        cases rest with
        | cons => cases lowered
        | nil =>
          simp only [Pure.pure, Except.pure, Except.ok.injEq] at lowered
          subst p
          exact (atomize_packed rhs t ((lowerExpr_slots scope expr s he).2.2 packed)).2

private theorem prepare_packed (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p) :
    Packed 0 p.bindings := by
  rw [prepareSurface0_purpose_indep ast purpose .admission, bodyWorker.2 ast] at prepared
  split at prepared
  · exact body_packed [] {} ast.closeBrace ast.body prepared ⟨rfl, trivial⟩
  · cases prepared

/-! The bindings a program prepares to are at most its tokens: an addition makes at most two bindings
beyond its operands', and has an operator token and a token of each operand. -/

mutual
  private theorem expr_tokens : ∀ {tokens : List Surface0.Token} {e : Surface0.Expr},
      Surface0.ExprDerives tokens e → Slice0Source.operandSlots e + 1 ≤ tokens.length
    | _, _, .expr first more => by
      rw [List.length_append]
      exact tail_tokens more (expr_tokens_atom first)

  private theorem tail_tokens : ∀ {lhs : Surface0.Expr} {tokens : List Surface0.Token} {e : Surface0.Expr},
      Surface0.TailDerives lhs tokens e → ∀ {before : Nat}, Slice0Source.operandSlots lhs + 1 ≤ before →
        Slice0Source.operandSlots e + 1 ≤ before + tokens.length
    | _, _, _, .nil _, _, h => h
    | lhs, _, _, .more (rhs := rhs) (op := op) (head := head) (tail := tail) first more, before, h => by
      have right := expr_tokens_atom first
      have sum : Slice0Source.operandSlots (.add lhs rhs op) + 1 ≤ before + 1 + head.length := by
        rw [Slice0Source.operandSlots]
        split <;> omega
      have rest := tail_tokens more sum
      simp only [List.length_cons, List.length_append]
      omega

  private theorem expr_tokens_atom : ∀ {tokens : List Surface0.Token} {e : Surface0.Expr},
      Surface0.AtomDerives tokens e → Slice0Source.operandSlots e + 1 ≤ tokens.length
    | _, _, .integer .. => Nat.le_refl _
    | _, _, .local .. => Nat.le_refl _
    | _, _, .group _ _ inner => by
      have := expr_tokens inner
      simp only [List.length_cons, List.length_append]
      omega
end

private theorem body_tokens (scope : Scope) (s : State) (close : Surface0.Span)
    {tokens : List Surface0.Token} {body : List Surface0.Statement}
    (derived : Surface0.BodyDerives tokens body) {p : EarlyProgram}
    (lowered : lowerBody scope s close body = .ok p) (packed : StatePacked s) :
    p.bindings.length ≤ allocated s + tokens.length := by
  induction derived generalizing scope s with
  | nil => cases lowered
  | @bind head tail rhs rest name _ _ _ _ _ _ expr _ ih =>
    obtain ⟨_, r, t, he, after⟩ := lower_bind_success lowered
    obtain ⟨-, slots, keeps⟩ := lowerExpr_slots scope rhs s he
    have within := ih _ _ after (emit_packed r t _ _ (keeps packed))
    have written := expr_tokens expr
    rw [emit_next] at within
    simp only [List.length_append, List.length_cons, List.length_nil]
    omega
  | @ret head tail e rest _ _ expr _ _ =>
    rw [lower_ret] at lowered
    cases he : lowerExpr scope s e with
    | error => simp [he, Bind.bind, Except.bind] at lowered
    | ok result =>
      obtain ⟨r, t⟩ := result
      simp only [he, Bind.bind, Except.bind] at lowered
      cases rest with
      | cons => cases lowered
      | nil =>
        simp only [Pure.pure, Except.pure, Except.ok.injEq] at lowered
        subst p
        obtain ⟨-, slots, keeps⟩ := lowerExpr_slots scope e s he
        have written := expr_tokens expr
        have count := (atomize_packed r t (keeps packed)).1
        rw [atomize_slots] at count
        change (emitted (atomize r t).2).reverse.length ≤ _
        simp only [List.length_reverse, List.length_cons, List.length_append]
        omega

/-- **A program prepares to at most as many bindings as it has tokens.** -/
theorem prepareSurface0_bindings_le_tokens {tokens : List Surface0.Token} {ast : Surface0.Program}
    (derived : Surface0.Derives tokens ast) (purpose : Purpose) {p : EarlyProgram}
    (prepared : prepareSurface0 ast purpose = .ok p) : p.bindings.length ≤ tokens.length := by
  rw [prepareSurface0_purpose_indep ast purpose .admission, bodyWorker.2 ast] at prepared
  split at prepared
  · obtain ⟨_, _, _, _, _, _, _, _, body⟩ := derived
    have within := body_tokens [] {} _ body prepared ⟨rfl, trivial⟩
    have start : allocated {} = 0 := rfl
    simp only [List.length_append]
    omega
  · cases prepared

/-- Successful preparation preserves source execution, including the span of
the first trapping operation. The theorem applies to either preparation mode,
before the separate static or runtime-arithmetic admission check. -/
theorem prepareSurface0_preservesReported (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p) :
    Slice0Source.evalBodyWith report [] 0 ast.body = runLocatedWith report p := by
  rw [prepareSurface0_purpose_indep ast purpose .admission, bodyWorker.2 ast] at prepared
  split at prepared
  · simp only [Bind.bind, Except.bind, Pure.pure, Except.pure] at prepared
    symm
    exact body_correct report [] [] {} ast.closeBrace ast.body (fun _ _ h => by cases h)
      prepared (fun _ _ _ _ h => by cases h) (fun _ _ _ h => by exact (Nat.not_lt_zero _ h).elim)
  · cases prepared


end Report

private def read (env : Values) : Slice0.Atom → Except Fault Int
  | .lit n => .ok n
  | .var x =>
    match AList.lookup env x with
    | some value => .ok value
    | none => .error (.stuck .unbound)

private def evalRhs (env : Values) : Rhs → Except Fault Int
  | .atom a => read env a.atom
  | .add a b site => do
    let lhs ← read env a.atom
    let rhs ← read env b.atom
    Slice0Source.add site lhs rhs

private def evalBinding (env : Values) (b : LocatedBinding) : Except Fault Values := do
  let value ← match b.statement.e with
    | .atom a => read env a
    | .add a c => evalRhs env (.add ⟨a, b.operationSpan⟩ ⟨c, b.operationSpan⟩ b.operationSpan)
  return (b.statement.x, value) :: env

/-- Execute the bindings already emitted, oldest first. -/
private def evalPrefix : List LocatedBinding → Except Fault Values
  | [] => .ok []
  | b :: rest => evalPrefix rest >>= fun env => evalBinding env b



def runLocated (p : EarlyProgram) : Except Fault Int :=
  evalPrefix p.bindings.reverse >>= fun env => read env p.ret

private theorem readWith_erases (env : Values) (a : Slice0.Atom) :
    readWith (fun _ f => f) env a = read env a := by
  cases a <;> rfl

private theorem rhsWith_erases (position : Nat) (env : Values) (rhs : Rhs) :
    evalRhsWith (fun _ f => f) position env rhs = evalRhs env rhs := by
  cases rhs with
  | atom => apply readWith_erases
  | add a b site =>
    simp only [evalRhsWith, evalRhs, readWith_erases, Bind.bind, Except.bind]
    cases read env a.atom <;> try rfl
    rename_i lhs
    cases read env b.atom <;> try rfl
    rename_i rhs
    change (Slice0Source.add site lhs rhs).mapError id = Slice0Source.add site lhs rhs
    cases Slice0Source.add site lhs rhs <;> rfl

private theorem prefixWith_erases (bs : List LocatedBinding) :
    evalPrefixWith (fun _ f => f) bs = evalPrefix bs := by
  induction bs with
  | nil => rfl
  | cons b rest ih =>
    simp only [evalPrefixWith, evalPrefix, ih]
    cases evalPrefix rest with
    | error => rfl
    | ok env =>
      change evalBindingWith (fun _ f => f) env b = evalBinding env b
      cases b with
      | mk stmt site decl operands name =>
        cases stmt with
        | mk x expr =>
          cases expr <;> simp only [evalBindingWith, evalBinding, readWith_erases, rhsWith_erases]

theorem prepareSurface0_preservesLocated (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p) :
    Slice0Source.run ast = runLocated p := by
  have h := prepareSurface0_preservesReported (fun _ f => f) ast purpose prepared
  simpa only [Slice0Source.body_erases, Slice0Source.run, runLocatedWith, runLocated,
    prefixWith_erases, readWith_erases] using h

private def evalBindings (env : Values) (bs : List LocatedBinding) : Except Fault Values :=
  bs.foldlM evalBinding env

private theorem evalPrefix_append (pre tail : List LocatedBinding) :
    evalPrefix (tail ++ pre) =
      (evalPrefix pre >>= fun env => evalBindings env tail.reverse) := by
  induction tail with
  | nil =>
    simp only [List.nil_append]
    cases evalPrefix pre <;> rfl
  | cons b rest ih =>
    simp only [List.cons_append, evalPrefix, ih, List.reverse_cons, evalBindings,
      List.foldlM_append]
    cases evalPrefix pre with
    | error => rfl
    | ok env =>
      change (rest.reverse.foldlM evalBinding env >>= fun values => evalBinding values b) =
        (rest.reverse.foldlM evalBinding env >>= fun init => [b].foldlM evalBinding init)
      cases rest.reverse.foldlM evalBinding env with
      | error => rfl
      | ok init =>
        change evalBinding init b = (evalBinding init b >>= fun v => .ok v)
        cases evalBinding init b <;> rfl

private theorem runLocated_forward (p : EarlyProgram) :
    runLocated p = (evalBindings [] p.bindings >>= fun env => read env p.ret) := by
  unfold runLocated
  rw [← List.append_nil p.bindings.reverse, evalPrefix_append, List.reverse_reverse]
  rfl

private def slot (v : Int) : Slot := .val (.scalar (.int .u8 v))

private def coreEnv (env : Values) : Env := AList.map slot env

private def atomResult (env : Env) : Except Fault Int → R (Scalar × Env)
  | .ok v => .ok (.int .u8 v, env)
  | .error (.stuck reason) => .stuck reason
  | .error (.trap kind _) => .trap kind

private theorem core_read (env : Values) (atom : Slice0.Atom) :
    evalAtom [] (coreEnv env) atom.toCore = atomResult (coreEnv env) (read env atom) := by
  cases atom with
  | lit => rfl
  | var x =>
    simp only [Slice0.Atom.toCore, evalAtom, readVar, coreEnv, AList.lookup_map, read]
    cases AList.lookup env x <;> rfl

private def bindingResult : Except Fault Values → R Env
  | .ok env => .ok (coreEnv env)
  | .error (.stuck reason) => .stuck reason
  | .error (.trap kind _) => .trap kind

private theorem core_binding (env : Values) (b : LocatedBinding) :
    execStmt [] (coreEnv env) b.statement.toCore = bindingResult (evalBinding env b) := by
  obtain ⟨⟨x, e⟩, site, decl, reads, name⟩ := b
  cases e with
  | atom a =>
    have eval : evalExpr [] (coreEnv env) (Slice0.Atom.toCore a |> Expr.atom) =
        (match read env a with
          | .ok v => .ok (.scalar (.int .u8 v), coreEnv env)
          | .error (.stuck reason) => .stuck reason
          | .error (.trap kind _) => .trap kind) := by
      cases a with
      | lit => rfl
      | var y =>
        simp only [Slice0.Atom.toCore, evalExpr, readVar, coreEnv, AList.lookup_map, read]
        cases AList.lookup env y <;> rfl
    change (match evalExpr [] (coreEnv env) (.atom a.toCore) with
      | .ok (v, env') => R.ok ((x, Slot.val v) :: env')
      | .trap k => R.trap k
      | .stuck w => R.stuck w) = _
    rw [eval]
    change _ = bindingResult (read env a >>= fun v => .ok ((x, v) :: env))
    cases read env a with
    | ok => rfl
    | error fault => cases fault <;> rfl
  | add a b =>
    change (match evalExpr [] (coreEnv env) (.add a.toCore b.toCore) with
      | .ok (v, env') => R.ok ((x, Slot.val v) :: env')
      | .trap k => R.trap k
      | .stuck w => R.stuck w) =
      bindingResult (do let v ← evalRhs env (.add ⟨a, site⟩ ⟨b, site⟩ site)
                        return (x, v) :: env)
    simp only [evalExpr, core_read, evalRhs]
    cases read env a with
    | error fault => cases fault <;> rfl
    | ok lhs =>
      simp only [atomResult, core_read]
      cases read env b with
      | error fault => cases fault <;> rfl
      | ok rhs =>
        simp only [Bind.bind, Except.bind, Slice0Source.add, checkedAdd]
        by_cases fits : IntTy.u8.inRange (lhs + rhs) = true
        · simp only [fits, ↓reduceIte]; rfl
        · simp only [fits, ↓reduceIte]; rfl

private theorem evalBinding_trap {env : Values} {b : LocatedBinding} {kind : Trap}
    {operator : Surface0.Span} (h : evalBinding env b = .error (.trap kind operator)) :
    b.operationSpan = operator ∧ ∃ lhs rhs, b.statement.e = .add lhs rhs := by
  obtain ⟨⟨x, e⟩, site, decl, reads, name⟩ := b
  have read_ne_trap (a : Slice0.Atom) : read env a ≠ .error (.trap kind operator) := by
    cases a with
    | lit => intro falseEq; cases falseEq
    | var y =>
      intro falseEq
      cases hl : AList.lookup env y <;> simp only [read, hl] at falseEq <;> cases falseEq
  cases e with
  | atom a =>
    change (read env a >>= fun v => .ok ((x, v) :: env)) = _ at h
    cases hr : read env a with
    | ok v => rw [hr] at h; cases h
    | error fault =>
      rw [hr] at h
      cases h
      exact (read_ne_trap a hr).elim
  | add a b =>
    refine ⟨?_, a, b, rfl⟩
    change (evalRhs env (.add ⟨a, site⟩ ⟨b, site⟩ site) >>= fun v => .ok ((x, v) :: env)) = _ at h
    simp only [evalRhs] at h
    cases ha : read env a with
    | error fault =>
      rw [ha] at h
      cases h
      exact (read_ne_trap a ha).elim
    | ok lhs =>
      rw [ha] at h
      change ((read env b >>= Slice0Source.add site lhs) >>= fun v => .ok ((x, v) :: env)) = _ at h
      cases hb : read env b with
      | error fault =>
        rw [hb] at h
        cases h
        exact (read_ne_trap b hb).elim
      | ok rhs =>
        rw [hb] at h
        change (Slice0Source.add site lhs rhs >>= fun v => .ok ((x, v) :: env)) = _ at h
        unfold Slice0Source.add checkedAdd at h
        by_cases fits : IntTy.u8.inRange (lhs + rhs) = true <;>
          simp only [fits, ↓reduceIte, Bind.bind, Except.bind] at h
        · cases h
        · cases h
          rfl

private theorem firstTrap_binding (start : Nat) (env : Values) (bs : List LocatedBinding)
    (ret : Slice0.Atom) {kind : Trap} {operator : Surface0.Span}
    (trapped : (evalBindings env bs >>= fun after => read after ret) = .error (.trap kind operator)) :
    ∃ i b, bs[i]? = some b ∧ b.operationSpan = operator ∧
      (∃ lhs rhs, b.statement.e = .add lhs rhs) ∧
      let body := bs.map fun binding => binding.statement.toCore
      runBody [] (i + 1) start (coreEnv env) body (.ret ret.toCore) = .done (.trapped kind.kind ⟨start + i⟩) ∧
      ∀ fuel ≤ i, runBody [] fuel start (coreEnv env) body (.ret ret.toCore) = .outOfFuel := by
  induction bs generalizing env start with
  | nil =>
    change read env ret = _ at trapped
    cases ret with
    | lit => cases trapped
    | var x =>
      cases hl : AList.lookup env x <;> simp only [read, hl] at trapped <;> cases trapped
  | cons b bs ih =>
    change ((evalBinding env b >>= fun env => evalBindings env bs) >>= fun env => read env ret) = _
      at trapped
    cases h : evalBinding env b with
    | error fault =>
      rw [h] at trapped
      cases trapped
      obtain ⟨span, add⟩ := evalBinding_trap h
      refine ⟨0, b, rfl, span, add, ?_, ?_⟩
      · simp only [List.map_cons, runBody, core_binding, h]
        rfl
      · intro fuel le
        have zero : fuel = 0 := Nat.eq_zero_of_le_zero le
        subst fuel
        rfl
    | ok new =>
      rw [h] at trapped
      obtain ⟨i, binding, index, span, add, first, before⟩ := ih (start + 1) new trapped
      refine ⟨i + 1, binding, index, span, add, ?_, ?_⟩
      · simp only [List.map_cons, runBody, core_binding, h]
        rw [show start + (i + 1) = start + 1 + i by omega]
        exact first
      · intro fuel le
        cases fuel with
        | zero => rfl
        | succ fuel =>
          simp only [List.map_cons, runBody, core_binding, h]
          exact before fuel (Nat.le_of_succ_le_succ le)

/-- The source operator is the addition reached at the first trapping fuel, and the Core trap is
stamped with that binding's position. This identifies the prepared binding used for the runtime
diagnostic. -/
theorem prepareSurface0_firstTrap (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p)
    {kind : Trap} {operator : Surface0.Span}
    (trapped : Slice0Source.run ast = .error (.trap kind operator)) :
    ∃ i b, p.bindings[i]? = some b ∧ b.operationSpan = operator ∧
      (∃ lhs rhs, b.statement.e = .add lhs rhs) ∧
      let core := Slice0.toCore p.eraseLocations
      run core (i + 1) = .done (.trapped kind.kind ⟨i⟩) ∧ ∀ fuel ≤ i, run core fuel = .outOfFuel := by
  rw [prepareSurface0_preservesLocated ast purpose prepared, runLocated_forward] at trapped
  simpa only [run, Slice0.toCore, EarlyProgram.eraseLocations, List.map_map,
    Function.comp_def, coreEnv, AList.map, List.map_nil, Nat.zero_add] using
    firstTrap_binding 0 [] p.bindings p.ret trapped

private def evalRows (report : Nat → Fault → Nat × Fault) :
    Values → List LocatedBinding → Except (Nat × Fault) Values
  | env, [] => .ok env
  | env, b :: rest => evalBindingWith report env b >>= fun next => evalRows report next rest

private theorem evalRows_append (report : Nat → Fault → Nat × Fault)
    (env : Values) (pre tail : List LocatedBinding) :
    evalRows report env (pre ++ tail) =
      (evalRows report env pre >>= fun next => evalRows report next tail) := by
  induction pre generalizing env with
  | nil => rfl
  | cons b rest ih =>
    simp only [List.cons_append, evalRows]
    cases evalBindingWith report env b with
    | error => rfl
    | ok next => exact ih next

private theorem prefix_reported (report : Nat → Fault → Nat × Fault) (bs : List LocatedBinding) :
    evalPrefixWith report bs = evalRows report [] bs.reverse := by
  induction bs with
  | nil => rfl
  | cons b rest ih =>
    rw [List.reverse_cons, evalRows_append]
    simp only [evalPrefixWith, ih]
    cases evalRows report [] rest.reverse with
    | error => rfl
    | ok env =>
      change evalBindingWith report env b = (evalBindingWith report env b >>= fun next => .ok next)
      cases evalBindingWith report env b <;> rfl

private abbrev reportPosition (n : Nat) (f : Fault) := (n, f)

private theorem read_reported (env : Values) (a : Slice0.Atom) :
    readWith reportPosition env a = (read env a).mapError (reportPosition 0) := by
  cases a with
  | lit => rfl
  | var x =>
    simp only [readWith, read]
    cases AList.lookup env x <;> rfl

private theorem binding_reported (env : Values) (b : LocatedBinding) :
    evalBindingWith reportPosition env b =
      (evalBinding env b).mapError (fun
        | .trap kind site => (b.statement.x.id, .trap kind site)
        | .stuck reason => (0, .stuck reason)) := by
  obtain ⟨⟨x, expr⟩, site, decl, operands, name⟩ := b
  have readCases (a : Slice0.Atom) :
      ∃ v, read env a = .ok v ∨ read env a = .error (.stuck .unbound) := by
    cases a with
    | lit => exact ⟨_, .inl rfl⟩
    | var y =>
      cases h : AList.lookup env y with
      | none => exact ⟨0, .inr (by simp [read, h])⟩
      | some val => exact ⟨val, .inl (by simp [read, h])⟩
  cases expr with
  | atom a =>
    rcases readCases a with ⟨_, h | h⟩ <;>
      simp only [evalBindingWith, evalBinding, read_reported, h, Except.mapError,
        Bind.bind, Except.bind, Pure.pure, Except.pure]
  | add a b =>
    rcases readCases a with ⟨lhs, ha | ha⟩ <;>
      rcases readCases b with ⟨rhs, hb | hb⟩ <;>
      simp only [evalBindingWith, evalBinding, evalRhsWith, evalRhs, read_reported, ha, hb,
        Except.mapError, Bind.bind, Except.bind, Pure.pure, Except.pure]
    unfold Slice0Source.add checkedAdd
    by_cases fits : IntTy.u8.inRange (lhs + rhs) = true <;> simp only [fits, ↓reduceIte] <;> rfl

private theorem read_ne_trap (env : Values) (a : Slice0.Atom) (kind : Trap) (operator : Surface0.Span) :
    read env a ≠ .error (.trap kind operator) := by
  cases a with
  | lit => intro h; cases h
  | var y =>
    simp only [read]
    cases AList.lookup env y <;> intro h <;> cases h

private theorem core_finish (position : Nat) (env : Values) (atom : Slice0.Atom) :
    retOutcome [] position (coreEnv env) atom.toCore =
      Slice0Source.outcome ((read env atom).mapError (reportPosition 0)) := by
  unfold retOutcome
  rw [core_read]
  cases h : read env atom with
  | ok => rfl
  | error fault =>
    cases fault with
    | stuck => rfl
    | trap kind operator => exact absurd h (read_ne_trap env atom kind operator)

/-- The Core run of prepared bindings from position `start` is the Core outcome of the
slot-reporting located execution: an addition that traps at binding `start + i` is the Core trap
at that site. -/
private theorem core_runBindings (start : Nat) (env : Values) (bs : List LocatedBinding)
    (ret : Slice0.Atom) (packed : Packed start bs) :
    runBody [] (bs.length + 1) start (coreEnv env)
      (bs.map fun b => b.statement.toCore) (.ret ret.toCore) =
    Slice0Source.outcome (evalRows reportPosition env bs >>= fun next => readWith reportPosition next ret) := by
  induction bs generalizing env start with
  | nil =>
    simp only [evalRows, Bind.bind, Except.bind, read_reported]
    exact core_finish start env ret
  | cons b rest ih =>
    change (match execStmt [] (coreEnv env) b.statement.toCore with
      | .ok env' => runBody [] (rest.length + 1) (start + 1) env'
        (rest.map fun (b : LocatedBinding) => b.statement.toCore) (.ret ret.toCore)
      | .trap k => .done (.trapped k.kind ⟨start⟩)
      | .stuck w => .stuck w) = _
    rw [core_binding]
    simp only [evalRows, binding_reported]
    cases h : evalBinding env b with
    | ok new => exact ih (start + 1) new packed.2
    | error fault =>
      cases fault with
      | stuck => rfl
      | trap kind operator =>
        change Outcome.done (.trapped kind.kind ⟨start⟩) = .done (.trapped kind.kind ⟨b.statement.x.id⟩)
        rw [packed.1]

/-- The slot-reporting located execution of a packed prepared program reaches the ordinary Core
outcome at the fuel for all prepared statements and the return. -/
private theorem runLocated_outcome (p : EarlyProgram) (packed : Packed 0 p.bindings) :
    let core := Slice0.toCore p.eraseLocations
    Slice0Source.outcome (runLocatedWith reportPosition p) = run core (core.body.length + 1) := by
  intro core
  rw [runLocatedWith, prefix_reported, List.reverse_reverse]
  simpa only [run, core, Slice0.toCore, EarlyProgram.eraseLocations, List.map_map, List.length_map,
    Function.comp_def, coreEnv, AList.map, List.map_nil]
    using (core_runBindings 0 [] p.bindings p.ret packed).symm

/-- For both preparation modes, successful Slice 0 translation preserves the source's exit
status, or its first trap at the slot the source reports, in the embedded Core program. -/
theorem prepareSurface0_preservesExecution (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p) :
    let core := Slice0.toCore p.eraseLocations
    Slice0Source.outcome (Slice0Source.eval ast) = run core (core.body.length + 1) := by
  have h := prepareSurface0_preservesReported reportPosition ast purpose prepared
  change Slice0Source.outcome (Slice0Source.evalBodyWith reportPosition [] 0 ast.body) = _
  rw [h]
  exact runLocated_outcome p (prepare_packed ast purpose prepared)

private theorem reportedTrap (env : Values) (bs : List LocatedBinding) (ret : Slice0.Atom)
    (start slot : Nat) (span : Surface0.Span) (packed : Packed start bs)
    (trapped : (evalRows reportPosition env bs >>= fun next => readWith reportPosition next ret) =
      .error (slot, .trap .arithmeticOverflow span)) :
    ∃ i b, bs[i]? = some b ∧ slot = start + i ∧ b.operationSpan = span := by
  induction bs generalizing env start with
  | nil =>
    simp only [evalRows, Bind.bind, Except.bind, read_reported] at trapped
    cases ret with
    | lit => cases trapped
    | var x =>
      cases h : AList.lookup env x <;> simp only [read, h, Except.mapError] at trapped <;> cases trapped
  | cons b rest ih =>
    simp only [evalRows, binding_reported] at trapped
    cases h : evalBinding env b with
    | ok next =>
      rw [h] at trapped
      obtain ⟨i, row, index, pos, loc⟩ := ih next (start + 1) packed.2 trapped
      exact ⟨i + 1, row, index, by omega, loc⟩
    | error fault =>
      rw [h] at trapped
      cases fault with
      | stuck => cases trapped
      | trap kind operator =>
        change Except.error (b.statement.x.id, Fault.trap kind operator) = _ at trapped
        cases trapped
        exact ⟨0, b, rfl, packed.1, (evalBinding_trap h).1⟩

/-- The slot of a reported source trap is the position of the prepared binding at the operator. -/
theorem prepareSurface0_reportedTrap (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p)
    {slot : Nat} {span : Surface0.Span}
    (trapped : Slice0Source.evalBodyWith reportPosition [] 0 ast.body =
      .error (slot, .trap .arithmeticOverflow span)) :
    ∃ b, p.bindings[slot]? = some b ∧ b.operationSpan = span := by
  rw [prepareSurface0_preservesReported reportPosition ast purpose prepared,
    runLocatedWith, prefix_reported, List.reverse_reverse] at trapped
  obtain ⟨i, b, index, pos, loc⟩ :=
    reportedTrap [] p.bindings p.ret 0 slot span (prepare_packed ast purpose prepared) trapped
  exact ⟨b, by simpa [pos] using index, loc⟩

open Concrete.ImageTheorem (Elaborates ElaboratesExpr ElaboratesBindings)

private def statements (bs : List LocatedBinding) := bs.map (·.statement)

private def sites (bs : List LocatedBinding) : List Concrete.Elab.SourceSite :=
  bs.filterMap fun b => match b.statement.e with
    | .atom _ => none
    | .add .. => some ⟨b.statement.x, b.operationSpan⟩

private theorem emitted_bind (rhs : Rhs) (s : State) (decl : Option Surface0.Span)
    (name : ConstructName) :
    (emitted (emit rhs s decl name).2).reverse =
      (emitted s).reverse ++ [row rhs ⟨allocated s⟩ decl name] := by
  cases rhs <;> exact List.reverse_cons

private def Shape (scope : Scope) (purpose : Purpose) (expr : Surface0.Expr)
    (rows : List LocatedBinding) : Rhs → Prop
  | .atom a => rows = [] ∧ ElaboratesExpr purpose scope expr a.atom [] []
  | .add a b site => ∀ x, ElaboratesExpr purpose scope expr (.var x)
      (statements rows ++ [⟨x, .add a.atom b.atom⟩]) (sites rows ++ [⟨x, site⟩])

private theorem atomize_shape {scope : Scope} {purpose : Purpose} {e : Surface0.Expr}
    {s t : State} {rhs : Rhs} {rows : List LocatedBinding}
    (emits : (emitted t).reverse = (emitted s).reverse ++ rows)
    (shape : Shape scope purpose e rows rhs) :
    ∃ tail, (emitted (atomize rhs t).2).reverse = (emitted s).reverse ++ tail ∧
      ElaboratesExpr purpose scope e (atomize rhs t).1.atom (statements tail) (sites tail) := by
  cases rhs with
  | atom a =>
    obtain ⟨rfl, h⟩ := shape
    exact ⟨[], emits, h⟩
  | add a b site =>
    refine ⟨rows ++ [row (.add a b site) ⟨allocated t⟩ none (.unnamed none)], ?_, ?_⟩
    · change (emitted (emit (.add a b site) t none (.unnamed none)).2).reverse = _
      rw [emitted_bind, emits, List.append_assoc]
    · change ElaboratesExpr purpose scope e (.var ⟨allocated t⟩)
        (statements (rows ++ [_])) (sites (rows ++ [_]))
      simpa only [statements, sites, List.map_append, List.filterMap_append, List.map_cons,
        List.map_nil, List.filterMap_cons, List.filterMap_nil, row] using shape ⟨allocated t⟩

private theorem expr_shape (scope : Scope) (purpose : Purpose) (e : Surface0.Expr)
    (s : State) {rhs : Rhs} {t : State}
    (lowered : lowerExpr scope s e = .ok (rhs, t)) :
    ∃ rows, (emitted t).reverse = (emitted s).reverse ++ rows ∧ Shape scope purpose e rows rhs := by
  induction e generalizing s rhs t with
  | integer n suffix site =>
    letI : Decidable (Core.Slice0Rules.ExpectedTypeLiteral suffix) :=
      inferInstanceAs (Decidable (suffix = none))
    change (if _ then _ else _) = _ at lowered
    split at lowered
    · cases lowered
    · rename_i permitted
      cases lowered
      exact ⟨[], (List.append_nil _).symm, rfl, .integer n site (Decidable.byContradiction permitted)⟩
  | «local» name site =>
    change (match scope.lookup name with | some _ => _ | none => _) = _ at lowered
    split at lowered
    · rename_i x lookup
      cases lowered
      exact ⟨[], (List.append_nil _).symm, rfl, .local lookup⟩
    · cases lowered
  | add left right site ihLeft ihRight =>
    rw [lower_add] at lowered
    cases hl : lowerExpr scope s left with
    | error => simp [hl, Bind.bind, Except.bind] at lowered
    | ok leftResult =>
      obtain ⟨lhs, s₁⟩ := leftResult
      simp only [hl, Bind.bind, Except.bind] at lowered
      let l := lowerLeft lhs s₁ right
      change (lowerExpr scope l.2 right >>= _) = _ at lowered
      cases hr : lowerExpr scope l.2 right with
      | error => simp [hr, Bind.bind, Except.bind] at lowered
      | ok rightResult =>
        obtain ⟨rightRhs, s₃⟩ := rightResult
        simp only [hr, Bind.bind, Except.bind, Pure.pure, Except.pure,
          Except.ok.injEq, Prod.mk.injEq] at lowered
        obtain ⟨rfl, rfl⟩ := lowered
        obtain ⟨ls, emittedLeft, shapedLeft⟩ := ihLeft s hl
        obtain ⟨rs, emittedRight, shapedRight⟩ := ihRight l.2 hr
        obtain ⟨more, emittedMore, shapedMore⟩ := atomize_shape emittedRight shapedRight
        have combine (rows : List LocatedBinding)
            (emittedRows : (emitted l.2).reverse = (emitted s).reverse ++ rows)
            (joined : ∀ x, ElaboratesExpr purpose scope (.add left right site) (.var x)
              ((statements rows ++ statements more) ++
                [⟨x, .add l.1.atom (atomize rightRhs s₃).1.atom⟩])
              ((sites rows ++ sites more) ++ [⟨x, site⟩])) :
            ∃ rows, (emitted (atomize rightRhs s₃).2).reverse = (emitted s).reverse ++ rows ∧
              Shape scope purpose (.add left right site) rows
                (.add l.1 (atomize rightRhs s₃).1 site) := by
          refine ⟨rows ++ more, by rw [emittedMore, emittedRows, List.append_assoc], ?_⟩
          intro x
          simpa only [statements, sites, List.map_append, List.filterMap_append] using joined x
        cases right with
        | integer | «local» =>
          obtain ⟨rows, emittedRows, shapedRows⟩ := atomize_shape emittedLeft shapedLeft
          exact combine rows emittedRows (fun _ => .add trivial shapedRows shapedMore)
        | add r₁ r₂ rsite =>
          cases lhs with
          | atom a =>
            obtain ⟨rfl, shaped⟩ := shapedLeft
            let new := row (.atom a) ⟨allocated s₁⟩ none (.unnamed none)
            refine combine [new] ?_ ?_
            · change (emitted (emit (.atom a) s₁ none (.unnamed none)).2).reverse = _
              rw [emitted_bind, emittedLeft, List.append_nil]
            · intro x
              exact .addBindLeft shaped shapedMore
          | add a b inner =>
            let extra := row (.add a b inner) ⟨allocated s₁⟩ none (.unnamed none)
            refine combine (ls ++ [extra]) ?_ ?_
            · change (emitted (emit (.add a b inner) s₁ none (.unnamed none)).2).reverse = _
              rw [emitted_bind, emittedLeft, List.append_assoc]
            · intro x
              have leftShape : ElaboratesExpr purpose scope left l.1.atom
                  (statements (ls ++ [extra])) (sites (ls ++ [extra])) := by
                change ElaboratesExpr purpose scope left (.var ⟨allocated s₁⟩)
                  (statements (ls ++ [_])) (sites (ls ++ [_]))
                simpa only [extra, statements, sites, List.map_append, List.filterMap_append,
                  List.map_cons, List.map_nil, List.filterMap_cons, List.filterMap_nil, row] using
                  shapedLeft ⟨allocated s₁⟩
              exact .add (by simp [statements]) leftShape shapedMore


private theorem scoped_nodup {bound : List Var} {bs : List LocatedBinding}
    (wellScoped : BindingsWellScoped bound bs) :
    (bs.map fun b => b.statement.x).Nodup ∧
      ∀ x ∈ bs.map (fun b => b.statement.x), x ∉ bound := by
  induction bs generalizing bound with
  | nil => simp
  | cons b bs ih =>
    obtain ⟨fresh, _, rest⟩ := wellScoped
    obtain ⟨nodup, avoids⟩ := ih rest
    refine ⟨List.nodup_cons.mpr ⟨?_, nodup⟩, ?_⟩
    · intro hb
      exact avoids _ hb List.mem_cons_self
    · intro x hx hxBound
      rcases List.mem_cons.mp hx with same | tail
      · subst x
        exact fresh hxBound
      · exact avoids _ tail (List.mem_cons_of_mem _ hxBound)

private theorem body_shape (purpose : Purpose) (scope : Scope)
    (s : State) (close : Surface0.Span) (body : List Surface0.Statement) {p : EarlyProgram}
    (lowered : lowerBody scope s close body = .ok p) :
    ∃ (bindings : List Surface0.Binding) (e : Surface0.Expr) (span : Surface0.Span)
        (final : Scope) (bs tail : List LocatedBinding),
      (∀ seen, Surface0.checkLocatedBody.go seen body = .ok (seen.reverse ++ bindings, e, span)) ∧
      ElaboratesBindings purpose scope bindings final (statements bs) (sites bs) ∧
      ElaboratesExpr purpose final e p.ret (statements tail) (sites tail) ∧
      p.bindings = (emitted s).reverse ++ bs ++ tail := by
  induction body generalizing scope s with
  | nil => cases lowered
  | cons stmt rest ih =>
    cases stmt with
    | bind b span =>
      obtain ⟨legal, rhs, t, he, recurse⟩ := lower_bind_success lowered
      let name := ConstructName.named ⟨b.name⟩
      let issued := emit rhs t (some b.span) name
      obtain ⟨bindings, e, retSpan, final, bs, tail, checked, bound, returned, allRows⟩ :=
        ih ((b.name, issued.1.1) :: scope) issued.2 recurse
      obtain ⟨rows, emittedRhs, shape⟩ := expr_shape scope purpose b.rhs s he
      let last := row rhs ⟨allocated t⟩ (some b.span) name
      refine ⟨b :: bindings, e, retSpan, final, (rows ++ [last]) ++ bs, tail,
        ?_, ?_, returned, ?_⟩
      · intro seen
        change Surface0.checkLocatedBody.go (b :: seen) rest = _
        rw [checked, List.reverse_cons, List.append_assoc]
        rfl
      · cases rhs with
        | atom a =>
          obtain ⟨rfl, shaped⟩ := shape
          exact .atom legal shaped bound
        | add a c site =>
          have head : ElaboratesExpr purpose scope b.rhs (.var ⟨allocated t⟩)
              (statements (rows ++ [last])) (sites (rows ++ [last])) := by
            simpa only [last, statements, sites, List.map_append, List.filterMap_append,
              List.map_cons, List.map_nil, List.filterMap_cons, List.filterMap_nil, row]
              using shape ⟨allocated t⟩
          have nonempty : statements (rows ++ [last]) ≠ [] := by simp [statements]
          rw [show (statements ((rows ++ [last]) ++ bs)) =
            statements (rows ++ [last]) ++ statements bs from List.map_append,
            show sites ((rows ++ [last]) ++ bs) = sites (rows ++ [last]) ++ sites bs from
              List.filterMap_append]
          exact .operation legal head nonempty bound
      · change p.bindings = _ at allRows
        rw [allRows, show (emitted issued.2).reverse =
          (emitted t).reverse ++ [last] from emitted_bind rhs t _ _, emittedRhs]
        simp only [List.append_assoc]
    | ret e span =>
      rw [lower_ret] at lowered
      cases he : lowerExpr scope s e with
      | error => simp [he, Bind.bind, Except.bind] at lowered
      | ok result =>
        obtain ⟨rhs, t⟩ := result
        simp only [he, Bind.bind, Except.bind] at lowered
        cases rest with
        | cons next rest => cases lowered
        | nil =>
          simp only [Pure.pure, Except.pure, Except.ok.injEq] at lowered
          subst p
          obtain ⟨rows, emits, shape⟩ := expr_shape scope purpose e s he
          obtain ⟨tail, exactRows, returned⟩ := atomize_shape emits shape
          exact ⟨[], e, span, scope, [], tail, fun seen => by simp only [List.append_nil]; rfl,
            .nil _, returned, by simpa only [List.append_nil] using exactRows⟩

/-- The frozen translator implements the independent declarative elaboration
relation, including globally fresh IDs and ordered addition origins. -/
theorem prepareSurface0_elaborates (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p) :
    Elaborates purpose ast (Concrete.Elab.LocatedOutput.erase p) := by
  have fresh := (scoped_nodup (prepareSurface0_spec ast purpose prepared).1).1
  rw [prepareSurface0_purpose_indep ast purpose .admission, bodyWorker.2 ast] at prepared
  split at prepared
  · rename_i entry
    simp only [Bind.bind, Except.bind, Pure.pure, Except.pure] at prepared
    obtain ⟨bindings, e, span, final, bs, tail, checked, bound, returned, allRows⟩ :=
      body_shape purpose [] {} ast.closeBrace ast.body prepared
    refine ⟨entry, ?_, bindings, e, final, statements bs, statements tail, sites bs, sites tail,
      ?_, bound, returned, ?_, ?_⟩
    · simpa only [Concrete.Elab.Output.program, Concrete.Elab.LocatedOutput.erase,
        EarlyProgram.eraseLocations, List.map_map, Function.comp_def] using fresh
    · have h := checked []
      simp only [List.reverse_nil, List.nil_append] at h
      simp [Surface0.checkBody, Surface0.checkLocatedBody, h, Except.map]
    · change statements p.bindings = _
      change p.bindings = bs ++ tail at allRows
      rw [allRows]
      exact List.map_append
    · change sites p.bindings = _
      change p.bindings = bs ++ tail at allRows
      rw [allRows]
      exact List.filterMap_append
  · cases prepared

end ConcreteSpec.StageInterface.SurfacePreparation
