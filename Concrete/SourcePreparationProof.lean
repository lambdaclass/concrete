import Concrete.Elab
import ConcreteSpec.StageInterface
import ConcreteSpec.Proofs.Basics
import ConcreteSpec.Spec.Slice0SourceSemantics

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
  ⟨_, fun _ => rfl⟩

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
open ConcreteSpec.Core (AList ConstructName)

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

private def stateValues (s : State) := evalPrefix (emitted s)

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
    {a : Slice0.Atom} (ha : Available limit a) : read new a = read old a := by
  cases a with
  | lit => rfl
  | var x => simp only [read, h x ha]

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
    ∃ v, read env atom = .ok v := by
  cases atom with
  | lit n => exact ⟨n, rfl⟩
  | var x =>
    obtain ⟨v, hv⟩ := full x available
    exact ⟨v, by simp only [read, hv]⟩

/-- Extending a preparation state propagates any earlier fault and preserves
reads below its incoming allocation frontier on success. -/
private structure Advances (s t : State) : Prop where
  next : allocated s ≤ allocated t
  fault : ∀ err, stateValues s = .error err → stateValues t = .error err
  preserve : ∀ old new, stateValues s = .ok old → stateValues t = .ok new →
    Preserves (allocated s) old new

  populated : ∀ old new, stateValues s = .ok old → stateValues t = .ok new →
    Populated (allocated s) old → Populated (allocated t) new

private theorem Advances.refl (s : State) : Advances s s :=
  ⟨Nat.le_refl _, fun _ h => h, fun _ _ a b => by
    cases a.symm.trans b
    intro _ _
    rfl, fun _ _ a b => by
      cases a.symm.trans b
      exact id⟩

private theorem Advances.trans {s t u : State} (a : Advances s t) (b : Advances t u) :
    Advances s u := by
  have intermediate : ∀ new, stateValues u = .ok new → ∃ mid, stateValues t = .ok mid := by
    intro new h
    cases ht : stateValues t with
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
    stateValues (emit rhs s decl name).2 =
      (do let env ← stateValues s
          let value ← evalRhs env rhs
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
    (name : ConstructName) : Advances s (emit rhs s decl name).2 := by
  have shape : ∀ old new, stateValues s = .ok old →
      stateValues (emit rhs s decl name).2 = .ok new →
      ∃ value, new = (⟨allocated s⟩, value) :: old := by
    intro old new hs ht
    rw [emit_values] at ht
    cases he : evalRhs old rhs with
    | error err => simp [hs, he, Bind.bind, Except.bind] at ht
    | ok value =>
      simp [hs, he, Bind.bind, Except.bind, Pure.pure, Except.pure] at ht
      exact ⟨value, ht.symm⟩
  refine ⟨by rw [emit_next]; exact Nat.le_succ _, ?_, ?_, ?_⟩
  · intro err h
    simp [emit_values, h, Bind.bind, Except.bind]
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

private def pending (s : State) (rhs : Rhs) : Except Fault Int :=
  stateValues s >>= fun env => evalRhs env rhs

private theorem force_correct (rhs : Rhs) (s : State) :
    Advances s (force rhs s).2 ∧
      Available (allocated (force rhs s).2) (force rhs s).1.atom ∧
      pending (force rhs s).2 (.atom (force rhs s).1) = pending s rhs := by
  refine ⟨emit_advances .., ?_, ?_⟩
  · simp [force, Available, emit_id, emit_next]
  · simp only [pending, force, emit_values, emit_id]
    cases h : stateValues s with
    | error => rfl
    | ok env =>
      simp only [Bind.bind, Except.bind]
      cases he : evalRhs env rhs with
      | error => rfl
      | ok value =>
        change read ((⟨allocated s⟩, value) :: env) (.var ⟨allocated s⟩) = .ok value
        simp [read, AList.lookup]

private theorem atomize_correct (rhs : Rhs) (s : State)
    (available : RhsAvailable (allocated s) rhs) :
    Advances s (atomize rhs s).2 ∧
      Available (allocated (atomize rhs s).2) (atomize rhs s).1.atom ∧
      pending (atomize rhs s).2 (.atom (atomize rhs s).1) = pending s rhs := by
  cases rhs with
  | atom a => exact ⟨Advances.refl _, available, rfl⟩
  | add l r site => exact force_correct (.add l r site) s

private theorem lowerLeft_correct (rhs : Rhs) (s : State) (right : Surface0.Expr)
    (available : RhsAvailable (allocated s) rhs) :
    Advances s (lowerLeft rhs s right).2 ∧
      Available (allocated (lowerLeft rhs s right).2) (lowerLeft rhs s right).1.atom ∧
      pending (lowerLeft rhs s right).2 (.atom (lowerLeft rhs s right).1) = pending s rhs := by
  cases right with
  | add => exact force_correct rhs s
  | integer | «local» => exact atomize_correct rhs s available


private theorem pending_add {s t : State} {a b : LocatedAtom} (site : Surface0.Span)
    (advance : Advances s t) (ha : Available (allocated s) a.atom)
    (full : ∀ env, stateValues s = .ok env → Populated (allocated s) env) :
    pending t (.add a b site) =
      (do let lhs ← pending s (.atom a)
          let rhs ← pending t (.atom b)
          Slice0Source.add site lhs rhs) := by
  cases hs : stateValues s with
  | error err =>
    have ht := advance.fault err hs
    simp only [pending, hs, ht]
    rfl
  | ok old =>
    obtain ⟨lhs, hl⟩ := ha.read_ok (full old hs)
    cases ht : stateValues t with
    | error err =>
      simp only [pending, hs, ht, Bind.bind, Except.bind, evalRhs, hl]
    | ok new =>
      have same := (advance.preserve old new hs ht).read_eq ha
      simp only [pending, hs, ht, Bind.bind, Except.bind, evalRhs, same, hl]

private theorem lower_add (scope : Scope) (s : State) (left right : Surface0.Expr)
    (site : Surface0.Span) :
    lowerExpr scope s (.add left right site) =
      (do let (lhs, s₁) ← lowerExpr scope s left
          let (a, s₂) := lowerLeft lhs s₁ right
          let (rhs, s₃) ← lowerExpr scope s₂ right
          let (b, s₄) := atomize rhs s₃
          return (.add a b site, s₄)) := by
  cases right <;> rfl

private theorem expr_correct (scope : Scope) (src : Slice0Source.Env)
    (e : Surface0.Expr) (s : State) {rhs : Rhs} {t : State}
    (below : ScopeBelow scope (allocated s))
    (lowered : lowerExpr scope s e = .ok (rhs, t)) :
    Advances s t ∧ RhsAvailable (allocated t) rhs ∧
    (∀ old, stateValues s = .ok old → Resolves scope src old (allocated s) →
      Populated (allocated s) old → pending t rhs = Slice0Source.evalExpr src e) := by
  induction e generalizing s rhs t with
  | integer n suffix site =>
    letI : Decidable (Core.Slice0Rules.ExpectedTypeLiteral suffix) :=
      inferInstanceAs (Decidable (suffix = none))
    change (if _ then _ else _) = _ at lowered
    split at lowered
    · cases lowered
    · cases lowered
      exact ⟨Advances.refl _, trivial, fun _ h _ _ => by simp [pending, h, evalRhs, read,
        Slice0Source.evalExpr, Bind.bind, Except.bind]⟩
  | «local» name site =>
    change (match scope.lookup name with | some _ => _ | none => _) = _ at lowered
    split at lowered
    · rename_i x lookup
      cases lowered
      refine ⟨Advances.refl _, ?_, ?_⟩
      · exact below name x lookup
      · intro old hs resolves _
        have same := (resolves name x lookup).2
        simp [pending, hs, evalRhs, read, Slice0Source.evalExpr, same, Bind.bind, Except.bind] <;> rfl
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
        obtain ⟨adv₂, avail₂, correct₂⟩ := lowerLeft_correct lhs s₁ right avail₁
        obtain ⟨adv₃, avail₃, correct₃⟩ := ihRight l.2 (fun name x h =>
          Nat.lt_of_lt_of_le (below name x h) (Nat.le_trans adv₁.next adv₂.next)) hr
        obtain ⟨adv₄, avail₄, correct₄⟩ := atomize_correct rightRhs s₃ avail₃
        change Available (allocated l.2) l.1.atom at avail₂
        change pending l.2 (.atom l.1) = _ at correct₂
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
          rw [pending_add site advRight avail₂ (fun mid hm => advLeft.populated old mid hs hm full)]
          rw [leftValue, correct₄]
          simp only [Slice0Source.evalExpr]
          cases hm : stateValues l.2 with
          | error err =>
            have bad : Slice0Source.evalExpr src left = .error err := by
              rw [← leftValue]
              unfold pending
              rw [hm]
              rfl
            rw [bad]
            rfl
          | ok mid =>
            rw [correct₃ mid hm (resolves.advance advLeft.next (advLeft.preserve old mid hs hm))
              (advLeft.populated old mid hs hm full)]


/-- Execute the exact prepared bindings. A failure uses the operation span of
the first Core binding that traps. -/
def runLocated (p : EarlyProgram) : Except Fault Int :=
  evalPrefix p.bindings.reverse >>= fun env => read env p.ret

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
    (resolves : ∀ old, stateValues s = .ok old → Resolves scope src old (allocated s))
    (full : ∀ old, stateValues s = .ok old → Populated (allocated s) old) :
    runLocated p = (stateValues s >>= fun _ => Slice0Source.evalBody src body) := by
  induction body generalizing scope src s with
  | nil => cases lowered
  | cons stmt rest ih =>
    cases stmt with
    | bind binding span =>
      obtain ⟨_, rhs, t, he, tail⟩ := lower_bind_success lowered
      let issued := emit rhs t (some binding.span) (.named ⟨binding.name⟩)
      obtain ⟨advance, _, correct⟩ := expr_correct scope src binding.rhs s below he
      have b₁ : ScopeBelow scope (allocated t) :=
        fun name x h => Nat.lt_of_lt_of_le (below name x h) advance.next
      have b₂ := emit_scopeBelow b₁ rhs binding
      have executed : stateValues issued.2 =
          (do let env ← stateValues t
              let value ← evalRhs env rhs
              return (⟨allocated t⟩, value) :: env) :=
        emit_values rhs t _ _
      cases hs : stateValues s with
      | error err =>
        have ht := advance.fault err hs
        have hi : stateValues issued.2 = .error err := by rw [executed, ht]; rfl
        rw [ih ((binding.name, issued.1.1) :: scope) src issued.2 b₂ tail
          (by intro old h; rw [hi] at h; cases h)
          (by intro old h; rw [hi] at h; cases h), hi]
        rfl
      | ok old =>
        have value := correct old hs (resolves old hs) (full old hs)
        cases ht : stateValues t with
        | error err =>
          have hi : stateValues issued.2 = .error err := by rw [executed, ht]; rfl
          have bad : Slice0Source.evalExpr src binding.rhs = .error err := by
            rw [← value, pending, ht]; rfl
          rw [ih ((binding.name, issued.1.1) :: scope) src issued.2 b₂ tail
            (by intro env h; rw [hi] at h; cases h)
            (by intro env h; rw [hi] at h; cases h), hi]
          simp only [Slice0Source.evalBody, Bind.bind, Except.bind, bad]
        | ok env =>
          have rel := (resolves old hs).advance advance.next (advance.preserve old env hs ht)
          cases hv : evalRhs env rhs with
          | error err =>
            have hi : stateValues issued.2 = .error err := by
              rw [executed, ht]; change (evalRhs env rhs >>= _) = _; rw [hv]; rfl
            have bad : Slice0Source.evalExpr src binding.rhs = .error err := by
              rw [← value, pending, ht]; exact hv
            rw [ih ((binding.name, issued.1.1) :: scope) src issued.2 b₂ tail
              (by intro new h; rw [hi] at h; cases h)
              (by intro new h; rw [hi] at h; cases h), hi]
            simp only [Slice0Source.evalBody, Bind.bind, Except.bind, bad]
          | ok v =>
            have hi : stateValues issued.2 = .ok ((⟨allocated t⟩, v) :: env) := by
              rw [executed, ht]; change (evalRhs env rhs >>= _) = _; rw [hv]; rfl
            have good : Slice0Source.evalExpr src binding.rhs = .ok v := by
              rw [← value, pending, ht]; exact hv
            rw [ih ((binding.name, issued.1.1) :: scope) ((binding.name, v) :: src) issued.2 b₂ tail
              (by intro new h; rw [hi] at h; cases h; exact emit_resolves rhs binding rel v)
              (fun new h => (advance.trans (emit_advances rhs t _ _)).populated old new hs h (full old hs)),
              hi]
            simp only [Slice0Source.evalBody, Bind.bind, Except.bind, good]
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
          obtain ⟨advance, available, correct⟩ := expr_correct scope src expr s below he
          obtain ⟨_, _, atom⟩ := atomize_correct rhs t available
          simp only [runLocated, List.reverse_reverse]
          change pending (atomize rhs t).2 (.atom (atomize rhs t).1) = _
          rw [atom]
          cases hs : stateValues s with
          | error err =>
            rw [pending, advance.fault err hs]
            rfl
          | ok env =>
            exact correct env hs (resolves env hs) (full env hs)

/-- Successful preparation preserves source execution, including the span of
the first trapping operation. The theorem applies to either preparation mode,
before the separate static or runtime-arithmetic admission check. -/
theorem prepareSurface0_preservesLocated (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p) :
    Slice0Source.run ast = runLocated p := by
  rw [prepareSurface0_purpose_indep ast purpose .admission, bodyWorker.2 ast] at prepared
  split at prepared
  · simp only [Bind.bind, Except.bind, Pure.pure, Except.pure] at prepared
    symm
    exact body_correct [] [] {} ast.closeBrace ast.body (fun _ _ h => by cases h)
      prepared (fun _ _ _ _ h => by cases h) (fun _ _ _ h => by exact (Nat.not_lt_zero _ h).elim)
  · cases prepared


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

private theorem core_finish (env : Values) (atom : Slice0.Atom) :
    retOutcome [] (coreEnv env) atom.toCore = Slice0Source.outcome (read env atom) := by
  unfold retOutcome
  rw [core_read]
  cases read env atom with
  | ok => rfl
  | error fault => cases fault <;> rfl

private theorem core_runBindings (env : Values) (bs : List LocatedBinding) (ret : Slice0.Atom) :
    runBody [] (bs.length + 1) (coreEnv env)
      (bs.map fun b => b.statement.toCore) (.ret ret.toCore) =
    Slice0Source.outcome (evalBindings env bs >>= fun env => read env ret) := by
  induction bs generalizing env with
  | nil => exact core_finish env ret
  | cons b rest ih =>
    change (match execStmt [] (coreEnv env) b.statement.toCore with
      | .ok env' => runBody [] (rest.length + 1) env'
        (rest.map fun b => b.statement.toCore) (.ret ret.toCore)
      | .trap k => .trap k
      | .stuck w => .stuck w) =
      Slice0Source.outcome ((evalBinding env b >>= fun env => evalBindings env rest) >>=
        fun env => read env ret)
    rw [core_binding]
    cases evalBinding env b with
    | ok new => exact ih new
    | error fault => cases fault <;> rfl

/-- Erasing the trap location from the located execution yields the ordinary
Core outcome at the fuel for all prepared statements and the return. -/
theorem runLocated_outcome (p : EarlyProgram) :
    let core := Slice0.toCore p.eraseLocations
    Slice0Source.outcome (runLocated p) = run core (core.body.length + 1) := by
  rw [runLocated_forward]
  simpa only [run, Slice0.toCore, EarlyProgram.eraseLocations, List.map_map, List.length_map, Function.comp_def, coreEnv, AList.map, List.map_nil]
    using (core_runBindings [] p.bindings p.ret).symm

/-- For both preparation modes, successful Slice 0 translation preserves the
source exit status or first trap in the embedded Core program. -/
theorem prepareSurface0_preservesExecution (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p) :
    let core := Slice0.toCore p.eraseLocations
    Slice0Source.outcome (Slice0Source.run ast) = run core (core.body.length + 1) :=
  (congrArg Slice0Source.outcome (prepareSurface0_preservesLocated ast purpose prepared)).trans
    (runLocated_outcome p)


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

private theorem firstTrap_binding (env : Values) (bs : List LocatedBinding)
    (ret : Slice0.Atom) {kind : Trap} {operator : Surface0.Span}
    (trapped : (evalBindings env bs >>= fun after => read after ret) = .error (.trap kind operator)) :
    ∃ i b, bs[i]? = some b ∧ b.operationSpan = operator ∧
      (∃ lhs rhs, b.statement.e = .add lhs rhs) ∧
      let body := bs.map fun binding => binding.statement.toCore
      runBody [] (i + 1) (coreEnv env) body (.ret ret.toCore) = .trap kind ∧
      ∀ fuel ≤ i, runBody [] fuel (coreEnv env) body (.ret ret.toCore) = .outOfFuel := by
  induction bs generalizing env with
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
      obtain ⟨i, binding, index, span, add, first, before⟩ := ih new trapped
      refine ⟨i + 1, binding, index, span, add, ?_, ?_⟩
      · simp only [List.map_cons, runBody, core_binding, h]
        exact first
      · intro fuel le
        cases fuel with
        | zero => rfl
        | succ fuel =>
          simp only [List.map_cons, runBody, core_binding, h]
          exact before fuel (Nat.le_of_succ_le_succ le)

/-- The source operator is the addition reached at the first trapping fuel.
This identifies the prepared binding used for the runtime diagnostic. -/
theorem prepareSurface0_firstTrap (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p)
    {kind : Trap} {operator : Surface0.Span}
    (trapped : Slice0Source.run ast = .error (.trap kind operator)) :
    ∃ i b, p.bindings[i]? = some b ∧ b.operationSpan = operator ∧
      (∃ lhs rhs, b.statement.e = .add lhs rhs) ∧
      let core := Slice0.toCore p.eraseLocations
      run core (i + 1) = .trap kind ∧ ∀ fuel ≤ i, run core fuel = .outOfFuel := by
  rw [prepareSurface0_preservesLocated ast purpose prepared, runLocated_forward] at trapped
  simpa only [run, Slice0.toCore, EarlyProgram.eraseLocations, List.map_map,
    Function.comp_def, coreEnv, AList.map, List.map_nil] using
    firstTrap_binding [] p.bindings p.ret trapped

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

/-- A successfully prepared body passes the legacy evaluator's shape check. -/
theorem prepareSurface0_hasReturn (ast : Surface0.Program) (purpose : Purpose)
    {p : EarlyProgram} (prepared : prepareSurface0 ast purpose = .ok p) :
    ∃ shape, Surface0.checkBody ast.body = .ok shape := by
  obtain ⟨_, _, bindings, e, _, _, _, _, _, checked, _⟩ :=
    prepareSurface0_elaborates ast purpose prepared
  exact ⟨(bindings, e), checked⟩

end ConcreteSpec.StageInterface.SurfacePreparation

namespace ConcreteSpec.StageInterface.AdmissionInput

/-- The behavioral contract of a prepared payload when the input carried
Slice 0 source. An input already in Core has no source execution to compare. -/
def PreparedSourceExecution {language : CoreLanguage}
    (input : AdmissionInput language) (output : CoreInput language) : Prop :=
  match input with
  | .core _ => True
  | .pending project (.zero ast) eq =>
    ∃ p : EarlyProgram, output = ⟨project, slice0, .straightLine (.zero p) eq⟩ ∧
      Slice0Source.run ast = SurfacePreparation.runLocated p

theorem prepare_preservesSourceExecution {language : CoreLanguage} (input : AdmissionInput language)
    {purpose : SurfacePreparation.Purpose} {output : CoreInput language}
    (prepared : input.prepare purpose = .ok output) :
    input.PreparedSourceExecution output := by
  cases input with
  | core => trivial
  | pending project source eq =>
    cases source with
    | zero ast =>
      change (match SurfacePreparation.prepareSurface0 ast purpose with
        | .error reason => Except.error reason
        | .ok p => Except.ok (CoreInput.mk project slice0 (.straightLine (.zero p) eq))) =
          .ok output at prepared
      cases h : SurfacePreparation.prepareSurface0 ast purpose with
      | error reason => rw [h] at prepared; cases prepared
      | ok p =>
        rw [h] at prepared
        cases prepared
        exact ⟨p, rfl, SurfacePreparation.prepareSurface0_preservesLocated ast purpose h⟩

end ConcreteSpec.StageInterface.AdmissionInput
