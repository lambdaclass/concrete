import Lean
import ConcreteSpec.StageInterface
import ConcreteSpec.Proofs.Basics
import ConcreteSpec.Spec.Slice0SourceSemantics

namespace ConcreteSpec.StageInterface.SurfacePreparation
open Lean Elab Term

-- Reference the exact frozen implementation in kernel-checked proofs. At reseal,
-- the implementation lemmas can move alongside the private preparation workers.
local elab "prep% " id:ident : term => do
  let name := mkPrivateNameCore `ConcreteSpec.StageInterface
    (`ConcreteSpec.StageInterface.SurfacePreparation ++ id.getId)
  mkConstWithLevelParams name

private abbrev lowerExpr := prep% expr
private abbrev lowerBody := prep% body
private abbrev allocated := prep% State.next
private abbrev emitted := prep% State.bindings
private abbrev emit := prep% Rhs.bind
private abbrev atomize := prep% Rhs.asAtom

open Slice0Source (Fault)
open ConcreteSpec.Core (AList ConstructName)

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
      rw [lower_bind] at lowered
      by_cases named : Core.Slice0Rules.NamedBinding binding.name
      case neg => simp [named, Bind.bind, Except.bind, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at lowered
      simp only [named, ↓reduceIte, Pure.pure, Except.pure, Bind.bind, Except.bind] at lowered
      by_cases duplicate : binding.name ∈ scope.map Prod.fst
      case pos => simp [duplicate, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at lowered
      simp only [duplicate, ↓reduceIte] at lowered
      by_cases unreserved : Core.Slice0Rules.UnreservedLocal binding.name
      case neg => simp [unreserved, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at lowered
      simp only [unreserved, ↓reduceIte] at lowered
      cases he : lowerExpr scope s binding.rhs with
      | error err => simp [he] at lowered
      | ok result =>
        obtain ⟨rhs, t⟩ := result
        simp only [he] at lowered
        let issued := emit rhs t (some binding.span) (.named ⟨binding.name⟩)
        change lowerBody ((binding.name, issued.1.1) :: scope) issued.2 close rest = _ at lowered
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
          rw [ih ((binding.name, issued.1.1) :: scope) src issued.2 b₂ lowered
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
            rw [ih ((binding.name, issued.1.1) :: scope) src issued.2 b₂ lowered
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
              rw [ih ((binding.name, issued.1.1) :: scope) src issued.2 b₂ lowered
                (by intro new h; rw [hi] at h; cases h)
                (by intro new h; rw [hi] at h; cases h), hi]
              simp only [Slice0Source.evalBody, Bind.bind, Except.bind, bad]
            | ok v =>
              have hi : stateValues issued.2 = .ok ((⟨allocated t⟩, v) :: env) := by
                rw [executed, ht]; change (evalRhs env rhs >>= _) = _; rw [hv]; rfl
              have good : Slice0Source.evalExpr src binding.rhs = .ok v := by
                rw [← value, pending, ht]; exact hv
              rw [ih ((binding.name, issued.1.1) :: scope) ((binding.name, v) :: src) issued.2 b₂ lowered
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
  unfold prepareSurface0 at prepared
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

end ConcreteSpec.StageInterface.SurfacePreparation
