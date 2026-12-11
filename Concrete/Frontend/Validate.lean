import Concrete.Interfaces.Pipeline
import Concrete.Lex.StreamProofs
import Concrete.IntegratedCore
import ConcreteSpec.Proofs.SliceGrammar
import ConcreteSpec.Proofs.StageParser

/-! Universal stage validation proofs for the three registered front-end stages:
1. Lexer (`Concrete.Lex.lexStream` -> `Lexes` / `LexRefuses` + `TokensOrdered`).
2. Parser (`sliceParser slice` -> `Parsed.ElaborationDomain slice`, discharging Slice 0
   readiness via `earlyParser_elaborationDomain` and the parser input's `TokensOrdered`,
   and discharging every non-Slice-0 slice via `SliceElaboration`'s `.unsupportedSlice`).
3. Elaborator (`Concrete.IntegratedCore.elaborate slice` -> `SliceElaboration` + `Ready`).

Every parser, surface-preparation, `CoreInput.WF`, and standalone elaborator theorem is
proved constructively without `Classical.choice`. -/

namespace Concrete.Frontend.Validate

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.Core.SourcePathSpan
open ConcreteSpec.StageInterface
open ConcreteSpec.StageInterface.SurfacePreparation
open ConcreteSpec.StageGrammar
open ConcreteSpec.Surface0

/-! ## Section 1: Transparent mirror of `SurfacePreparation.prepareSurface0`

The sealed `prepareSurface0` is defined through private helpers. The mirror restates it with
public definitions so proofs elsewhere (`Concrete.Frontend.SurfaceRefusals`) can unfold it;
`prepareSurface0_eq_mirror` proves the two equal. -/

def mirrorRhsBind (rhs : Rhs) (s : State) (decl : Option ConcreteSpec.Surface0.Span := none)
    (name : ConstructName := .unnamed none) : (ConcreteSpec.Var × ConcreteSpec.Surface0.Span) × State :=
  match s with
  | .mk next bindings =>
    let x : ConcreteSpec.Var := ⟨next⟩
    let b : LocatedBinding := match rhs with
      | .atom a => ⟨⟨x, .atom a.atom⟩, a.span, decl.getD a.span, (), name⟩
      | .add l r site => ⟨⟨x, .add l.atom r.atom⟩, site, decl.getD site, (l.span, r.span), name⟩
    ((x, b.operationSpan), .mk (next + 1) (b :: bindings))

def mirrorRhsAsAtom (rhs : Rhs) (s : State) : LocatedAtom × State :=
  match rhs with
  | .atom a => (a, s)
  | .add .. =>
    let ((x, site), s) := mirrorRhsBind rhs s
    (⟨.var x, site⟩, s)

def mirrorExpr (scope : Scope) (s : State) : Expr → Except RefusalCause (Rhs × State)
  | .integer n suffix span =>
    letI : Decidable (Slice0Rules.ExpectedTypeLiteral suffix) := inferInstanceAs (Decidable (suffix = none))
    if ¬ Slice0Rules.ExpectedTypeLiteral suffix then .error (.surface (.integerSuffix span))
    else .ok (.atom ⟨.lit n, span⟩, s)
  | .local name span =>
    match scope.lookup name with
    | some x => .ok (.atom ⟨.var x, span⟩, s)
    | none => .error (.surface (.unknownLocal name span))
  | .add left right site => do
    let (lhs, s) ← mirrorExpr scope s left
    let (a, s) := match right with
      | .add .. =>
        let ((x, span), s) := mirrorRhsBind lhs s
        (⟨.var x, span⟩, s)
      | .integer .. | .local .. => mirrorRhsAsAtom lhs s
    let (rhs, s) ← mirrorExpr scope s right
    let (b, s) := mirrorRhsAsAtom rhs s
    return (.add a b site, s)

def mirrorBody (scope : Scope) (s : State) (closeBrace : ConcreteSpec.Surface0.Span) :
    List Statement → Except RefusalCause EarlyProgram
  | [] => .error (.surface (.fallthrough closeBrace))
  | .bind binding _ :: rest => do
    letI : Decidable (Slice0Rules.NamedBinding binding.name) := inferInstanceAs (Decidable (binding.name ≠ "_"))
    unless Slice0Rules.NamedBinding binding.name do .error (.surface (.wildcard binding.span))
    if binding.name ∈ scope.map Prod.fst then .error (.surface (.duplicateBinder binding.name binding.span))
    letI : Decidable (Slice0Rules.UnreservedLocal binding.name) := inferInstanceAs (Decidable (UnreservedLocalName binding.name))
    unless Slice0Rules.UnreservedLocal binding.name do .error (.surface (.reservedBinder binding.name binding.span))
    let (rhs, s) ← mirrorExpr scope s binding.rhs
    let ((x, _), s) := mirrorRhsBind rhs s (some binding.span) (.named ⟨binding.name⟩)
    mirrorBody ((binding.name, x) :: scope) s closeBrace rest
  | .ret value span :: rest => do
    let (rhs, s) ← mirrorExpr scope s value
    let (ret, s) := mirrorRhsAsAtom rhs s
    if let next :: _ := rest then
      .error (.surface (.unreachable next.span))
    match s with
    | .mk _ bindings => return ⟨bindings.reverse, ret.atom, span, ret.span⟩

def mirrorPrepareSurface0 (ast : Program) : Except RefusalCause EarlyProgram := do
  letI : Decidable (Slice0Rules.EntryName ast.name) := inferInstanceAs (Decidable (ast.name = "main"))
  unless Slice0Rules.EntryName ast.name do .error (.surface (.unexpectedEntry ast.nameSpan))
  mirrorBody [] (.mk 0 []) ast.closeBrace ast.body

private theorem except_bind_congr {ε α β : Type} {x y : Except ε α} {f g : α → Except ε β}
    (hxy : x = y) (hfg : ∀ a, f a = g a) :
    Except.bind x f = Except.bind y g := by
  subst hxy
  cases x with
  | error _ => rfl
  | ok a => exact hfg a

/-- The mirror computes the sealed surface preparation exactly, for either purpose. -/
theorem prepareSurface0_eq_mirror (ast : Program) (purpose : Purpose) :
    prepareSurface0 ast purpose = mirrorPrepareSurface0 ast := by
  rw [prepareSurface0_eq_reference]
  unfold prepareSurface0Reference mirrorPrepareSurface0
  letI : Decidable (Slice0Rules.EntryName ast.name) := inferInstanceAs (Decidable (ast.name = "main"))
  if hname : Slice0Rules.EntryName ast.name then
    simp only [hname, ↓reduceIte, Pure.pure, Except.pure, Bind.bind, Except.bind]
    generalize ([] : Scope) = scope
    generalize (State.mk 0 []) = s
    induction ast.body generalizing scope s with
    | nil => rfl
    | cons stmt rest ih =>
      cases stmt with
      | bind binding stmtSpan =>
        conv => lhs; whnf
        dsimp only [mirrorBody]
        letI : Decidable (Slice0Rules.NamedBinding binding.name) := inferInstanceAs (Decidable (binding.name ≠ "_"))
        if h1 : Slice0Rules.NamedBinding binding.name then
          simp only [h1, ↓reduceIte, Pure.pure, Except.pure, Bind.bind, Except.bind]
          if h2 : binding.name ∈ scope.map Prod.fst then
            simp [h2, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw]
          else
            simp only [h2, ↓reduceIte]
            letI : Decidable (Slice0Rules.UnreservedLocal binding.name) := inferInstanceAs (Decidable (UnreservedLocalName binding.name))
            if h3 : Slice0Rules.UnreservedLocal binding.name then
              simp only [h3, ↓reduceIte]
              refine except_bind_congr (f := _) (g := _) ?_ (fun ⟨_, _⟩ => ih _ _)
              induction binding.rhs generalizing s with
              | integer n suf sp => cases suf <;> rfl
              | «local» nm sp =>
                conv => lhs; whnf
                dsimp only [mirrorExpr]
                cases scope.lookup nm <;> rfl
              | add left right site ihL ihR =>
                conv => lhs; whnf
                dsimp only [mirrorExpr, Bind.bind, Except.bind, Pure.pure, Except.pure]
                refine except_bind_congr (ihL s) fun ⟨lhs, s₁⟩ => ?_
                cases right <;> exact except_bind_congr (ihR _) (fun _ => rfl)
            else
              simp [h3, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw]
        else
          simp [h1, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw, Bind.bind, Except.bind]
      | ret value retSpan =>
        conv => lhs; whnf
        dsimp only [mirrorBody]
        simp only [Pure.pure, Except.pure, Bind.bind, Except.bind]
        refine except_bind_congr (f := _) (g := _) ?_ (fun ⟨_, _⟩ => by cases rest <;> rfl)
        induction value generalizing s with
        | integer n suf sp => cases suf <;> rfl
        | «local» nm sp =>
          conv => lhs; whnf
          dsimp only [mirrorExpr]
          cases scope.lookup nm <;> rfl
        | add left right site ihL ihR =>
          conv => lhs; whnf
          dsimp only [mirrorExpr, Bind.bind, Except.bind, Pure.pure, Except.pure]
          refine except_bind_congr (ihL s) fun ⟨lhs, s₁⟩ => ?_
          cases right <;> exact except_bind_congr (ihR _) (fun _ => rfl)
  else
    simp [hname, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw, Bind.bind, Except.bind]

/-! ## Section 2: Span binding and binding-name uniqueness across `prepareSurface0` -/

private def LocatedBindingSpansBind (project : Project) (b : LocatedBinding) : Prop :=
  SurfaceSpanBinds project b.operationSpan ∧
  SurfaceSpanBinds project b.declarationSpan ∧
  match b with
  | ⟨⟨_, .atom _⟩, _, _, _, _⟩ => True
  | ⟨⟨_, .add _ _⟩, _, _, (ls, rs), _⟩ => SurfaceSpanBinds project ls ∧ SurfaceSpanBinds project rs

private def EarlyProgramSpansBind (project : Project) (p : EarlyProgram) : Prop :=
  (∀ b ∈ p.bindings, LocatedBindingSpansBind project b) ∧
  SurfaceSpanBinds project p.returnSpan ∧
  SurfaceSpanBinds project p.resultSpan

private def namedOf : ConstructName → Option ConcreteSpec.Name
  | .named n => some n
  | .unnamed _ => none

private def ValidBindingNames (bindings : List LocatedBinding) : Prop :=
  (∀ b ∈ bindings, match b.name with
    | .named _ | .unnamed none => True
    | .unnamed (some _) => False) ∧
  (bindings.filterMap (fun b => namedOf b.name)).Nodup

private def RhsSpansBind (project : Project) : Rhs → Prop
  | .atom a => SurfaceSpanBinds project a.span
  | .add l r site =>
    SurfaceSpanBinds project l.span ∧ SurfaceSpanBinds project r.span ∧ SurfaceSpanBinds project site

private def StateInv (project : Project) (scope : Scope) : State → Prop
  | .mk _ bindings =>
    (∀ b ∈ bindings, LocatedBindingSpansBind project b) ∧
    (∀ b ∈ bindings, match b.name with
      | .named n => n.text ∈ scope.map Prod.fst
      | .unnamed none => True
      | .unnamed (some _) => False) ∧
    (bindings.filterMap (fun b => namedOf b.name)).Nodup

private def RefusalSpansBind (project : Project) (refusal : RefusalCause) : Prop :=
  (∃ span, refusal.primary.Binds project span) ∧
  ∀ related ∈ refusal.related, ∃ span, related.2.Binds project span

private theorem surfaceRefusal_binds {project : Project} {issue : Surface0Issue}
    (h : SurfaceSpanBinds project (match issue with
      | .unexpectedEntry s | .wildcard s | .fallthrough s | .unreachable s
      | .integerSuffix s | .unknownLocal _ s | .duplicateBinder _ s | .reservedBinder _ s => s)) :
    RefusalSpansBind project (.surface issue) := by
  cases issue <;> exact ⟨h, fun _ hm => nomatch hm⟩

private theorem mirrorRhsBind_unnamed_inv {project : Project} {scope : Scope}
    {rhs : Rhs} {s : State} (hs : StateInv project scope s) (hr : RhsSpansBind project rhs) :
    let res := mirrorRhsBind rhs s none (.unnamed none)
    StateInv project scope res.2 ∧ SurfaceSpanBinds project res.1.2 := by
  cases s with
  | mk next bindings =>
    obtain ⟨hspans, hnames, hnodup⟩ := hs
    cases rhs with
    | atom a =>
      refine ⟨⟨?_, ?_, hnodup⟩, hr⟩
      · intro b hb
        rcases List.mem_cons.mp hb with rfl | hb
        · exact ⟨hr, hr, trivial⟩
        · exact hspans b hb
      · intro b hb
        rcases List.mem_cons.mp hb with rfl | hb
        · trivial
        · exact hnames b hb
    | add l r site =>
      obtain ⟨hl, hr', hsite⟩ := hr
      refine ⟨⟨?_, ?_, hnodup⟩, hsite⟩
      · intro b hb
        rcases List.mem_cons.mp hb with rfl | hb
        · exact ⟨hsite, hsite, hl, hr'⟩
        · exact hspans b hb
      · intro b hb
        rcases List.mem_cons.mp hb with rfl | hb
        · trivial
        · exact hnames b hb

private theorem mirrorRhsBind_named_inv {project : Project} {scope : Scope}
    {rhs : Rhs} {s : State} {nm : String} {declSpan : ConcreteSpec.Surface0.Span}
    (hs : StateInv project scope s) (hr : RhsSpansBind project rhs)
    (hdecl : SurfaceSpanBinds project declSpan)
    (hfresh : nm ∉ scope.map Prod.fst) :
    let res := mirrorRhsBind rhs s (some declSpan) (.named ⟨nm⟩)
    StateInv project ((nm, res.1.1) :: scope) res.2 := by
  cases s with
  | mk next bindings =>
    obtain ⟨hspans, hnames, hnodup⟩ := hs
    have hnotMem : (⟨nm⟩ : ConcreteSpec.Name) ∉ bindings.filterMap (fun b => namedOf b.name) := by
      intro hmem
      obtain ⟨b, hb, hfb⟩ := List.mem_filterMap.mp hmem
      have hbName := hnames b hb
      cases hbn : b.name with
      | unnamed _ => simp [hbn, namedOf] at hfb
      | named n =>
        simp only [hbn, namedOf, Option.some.injEq] at hfb
        rw [hbn] at hbName
        rw [hfb] at hbName
        exact hfresh hbName
    cases rhs with
    | atom a =>
      refine ⟨?_, ?_, List.nodup_cons.mpr ⟨hnotMem, hnodup⟩⟩
      · intro b hb
        rcases List.mem_cons.mp hb with rfl | hb
        · exact ⟨hr, hdecl, trivial⟩
        · exact hspans b hb
      · intro b hb
        rcases List.mem_cons.mp hb with rfl | hb
        · exact List.mem_cons_self
        · have hbName := hnames b hb
          cases hbn : b.name with
          | unnamed u =>
            rw [hbn] at hbName
            cases u with
            | none => trivial
            | some _ => exact False.elim hbName
          | named n => rw [hbn] at hbName; exact List.mem_cons_of_mem _ hbName
    | add l r site =>
      obtain ⟨hl, hr', hsite⟩ := hr
      refine ⟨?_, ?_, List.nodup_cons.mpr ⟨hnotMem, hnodup⟩⟩
      · intro b hb
        rcases List.mem_cons.mp hb with rfl | hb
        · exact ⟨hsite, hdecl, hl, hr'⟩
        · exact hspans b hb
      · intro b hb
        rcases List.mem_cons.mp hb with rfl | hb
        · exact List.mem_cons_self
        · have hbName := hnames b hb
          cases hbn : b.name with
          | unnamed u =>
            rw [hbn] at hbName
            cases u with
            | none => trivial
            | some _ => exact False.elim hbName
          | named n => rw [hbn] at hbName; exact List.mem_cons_of_mem _ hbName

private theorem mirrorRhsAsAtom_inv {project : Project} {scope : Scope}
    {rhs : Rhs} {s : State} (hs : StateInv project scope s) (hr : RhsSpansBind project rhs) :
    let res := mirrorRhsAsAtom rhs s
    StateInv project scope res.2 ∧ SurfaceSpanBinds project res.1.span := by
  cases rhs with
  | atom a => exact ⟨hs, hr⟩
  | add l r site => exact mirrorRhsBind_unnamed_inv hs hr

private theorem mirrorExpr_inv {project : Project} {scope : Scope} (e : Expr) (s : State)
    (hs : StateInv project scope s) (he : ExprSpansBind project e) :
    match mirrorExpr scope s e with
    | .ok (rhs, s') => StateInv project scope s' ∧ RhsSpansBind project rhs
    | .error refusal => RefusalSpansBind project refusal := by
  induction e generalizing s with
  | integer n suffix span =>
    unfold mirrorExpr
    letI : Decidable (Slice0Rules.ExpectedTypeLiteral suffix) := inferInstanceAs (Decidable (suffix = none))
    if hsuf : Slice0Rules.ExpectedTypeLiteral suffix then
      simp only [hsuf, not_true_eq_false, ↓reduceIte]
      exact ⟨hs, he⟩
    else
      simp only [hsuf, not_false_eq_true, ↓reduceIte]
      exact surfaceRefusal_binds he
  | «local» name span =>
    unfold mirrorExpr
    cases hlk : scope.lookup name with
    | some x => exact ⟨hs, he⟩
    | none => exact surfaceRefusal_binds he
  | add left right site ihL ihR =>
    obtain ⟨heL, heR, hsite⟩ := he
    unfold mirrorExpr
    simp only [Bind.bind, Except.bind, Pure.pure, Except.pure]
    have hL := ihL s hs heL
    cases hml : mirrorExpr scope s left with
    | error refusal =>
      rw [hml] at hL
      exact hL
    | ok pairL =>
      rcases pairL with ⟨lhs, s₁⟩
      rw [hml] at hL
      obtain ⟨hs₁, hlhs⟩ := hL
      have hA : StateInv project scope
            (match right with
            | .add .. => (mirrorRhsBind lhs s₁).2
            | .integer .. | .local .. => (mirrorRhsAsAtom lhs s₁).2) ∧
          SurfaceSpanBinds project
            (match right with
            | .add .. => (mirrorRhsBind lhs s₁).1.2
            | .integer .. | .local .. => (mirrorRhsAsAtom lhs s₁).1.span) := by
        cases right with
        | add _ _ _ => exact mirrorRhsBind_unnamed_inv hs₁ hlhs
        | integer _ _ _ => exact mirrorRhsAsAtom_inv hs₁ hlhs
        | «local» _ _ => exact mirrorRhsAsAtom_inv hs₁ hlhs
      cases right with
      | add r₁ r₂ rsite =>
        dsimp only at hA ⊢
        have hR := ihR (mirrorRhsBind lhs s₁).2 hA.1 heR
        cases hmr : mirrorExpr scope (mirrorRhsBind lhs s₁).2 (.add r₁ r₂ rsite) with
        | error refusal => rw [hmr] at hR; exact hR
        | ok pairR =>
          rcases pairR with ⟨rhs, s₂⟩
          rw [hmr] at hR
          obtain ⟨hs₂, hrhs⟩ := hR
          obtain ⟨hs₃, hbSpan⟩ := mirrorRhsAsAtom_inv hs₂ hrhs
          exact ⟨hs₃, hA.2, hbSpan, hsite⟩
      | integer n suf sp =>
        dsimp only at hA ⊢
        have hR := ihR (mirrorRhsAsAtom lhs s₁).2 hA.1 heR
        cases hmr : mirrorExpr scope (mirrorRhsAsAtom lhs s₁).2 (.integer n suf sp) with
        | error refusal => rw [hmr] at hR; exact hR
        | ok pairR =>
          rcases pairR with ⟨rhs, s₂⟩
          rw [hmr] at hR
          obtain ⟨hs₂, hrhs⟩ := hR
          obtain ⟨hs₃, hbSpan⟩ := mirrorRhsAsAtom_inv hs₂ hrhs
          exact ⟨hs₃, hA.2, hbSpan, hsite⟩
      | «local» nm sp =>
        dsimp only at hA ⊢
        have hR := ihR (mirrorRhsAsAtom lhs s₁).2 hA.1 heR
        cases hmr : mirrorExpr scope (mirrorRhsAsAtom lhs s₁).2 (.local nm sp) with
        | error refusal => rw [hmr] at hR; exact hR
        | ok pairR =>
          rcases pairR with ⟨rhs, s₂⟩
          rw [hmr] at hR
          obtain ⟨hs₂, hrhs⟩ := hR
          obtain ⟨hs₃, hbSpan⟩ := mirrorRhsAsAtom_inv hs₂ hrhs
          exact ⟨hs₃, hA.2, hbSpan, hsite⟩

private theorem list_filterMap_reverse {α β : Type} (f : α → Option β) (xs : List α) :
    xs.reverse.filterMap f = (xs.filterMap f).reverse := by
  induction xs with
  | nil => rfl
  | cons x rest ih =>
    simp only [List.reverse_cons, List.filterMap_append, List.filterMap_cons, List.filterMap_nil, ih]
    cases f x <;> simp

private theorem nodup_singleton {α : Type} (x : α) : ([x] : List α).Nodup :=
  List.pairwise_singleton _ x

private theorem nodup_reverse {α : Type} {xs : List α} (h : xs.Nodup) : xs.reverse.Nodup := by
  induction xs with
  | nil => exact List.nodup_nil
  | cons x rest ih =>
    obtain ⟨hnotin, htail⟩ := List.nodup_cons.mp h
    rw [List.reverse_cons]
    exact List.nodup_append.mpr ⟨ih htail, nodup_singleton x, fun a ha b hb => by
      rcases List.mem_singleton.mp hb with rfl
      intro heq
      subst heq
      exact hnotin (List.mem_reverse.mp ha)⟩

private theorem mirrorBody_inv {project : Project} (closeBrace : ConcreteSpec.Surface0.Span)
    (hcb : SurfaceSpanBinds project closeBrace) (stmts : List Statement)
    (scope : Scope) (s : State) (hs : StateInv project scope s)
    (hstmts : ∀ st ∈ stmts, StmtSpansBind project st) :
    match mirrorBody scope s closeBrace stmts with
    | .ok p => EarlyProgramSpansBind project p ∧ ValidBindingNames p.bindings
    | .error refusal => RefusalSpansBind project refusal := by
  induction stmts generalizing scope s with
  | nil => exact surfaceRefusal_binds hcb
  | cons stmt rest ih =>
    have hHead : StmtSpansBind project stmt := hstmts stmt List.mem_cons_self
    have hTail : ∀ st ∈ rest, StmtSpansBind project st :=
      fun st hst => hstmts st (List.mem_cons_of_mem _ hst)
    cases stmt with
    | bind binding stmtSpan =>
      obtain ⟨hbSpan, heRhs, _⟩ := hHead
      unfold mirrorBody
      letI : Decidable (Slice0Rules.NamedBinding binding.name) := inferInstanceAs (Decidable (binding.name ≠ "_"))
      if h1 : Slice0Rules.NamedBinding binding.name then
        simp only [h1, ↓reduceIte, Pure.pure, Except.pure, Bind.bind, Except.bind]
        if h2 : binding.name ∈ scope.map Prod.fst then
          simp only [h2, ↓reduceIte]
          exact surfaceRefusal_binds hbSpan
        else
          simp only [h2, ↓reduceIte]
          letI : Decidable (Slice0Rules.UnreservedLocal binding.name) := inferInstanceAs (Decidable (UnreservedLocalName binding.name))
          if h3 : Slice0Rules.UnreservedLocal binding.name then
            simp only [h3, ↓reduceIte]
            have hE := mirrorExpr_inv binding.rhs s hs heRhs
            cases hme : mirrorExpr scope s binding.rhs with
            | error refusal => rw [hme] at hE; exact hE
            | ok pair =>
              rcases pair with ⟨rhs, s₁⟩
              rw [hme] at hE
              obtain ⟨hs₁, hrhs⟩ := hE
              exact ih _ _ (mirrorRhsBind_named_inv hs₁ hrhs hbSpan h2) hTail
          else
            simp only [h3, ↓reduceIte]
            exact surfaceRefusal_binds hbSpan
      else
        simp only [h1, ↓reduceIte, Bind.bind, Except.bind]
        exact surfaceRefusal_binds hbSpan
    | ret value retSpan =>
      obtain ⟨heVal, hretSpan⟩ := hHead
      unfold mirrorBody
      simp only [Pure.pure, Except.pure, Bind.bind, Except.bind]
      have hE := mirrorExpr_inv value s hs heVal
      cases hme : mirrorExpr scope s value with
      | error refusal => rw [hme] at hE; exact hE
      | ok pair =>
        rcases pair with ⟨rhs, s₁⟩
        rw [hme] at hE
        obtain ⟨hs₁, hrhs⟩ := hE
        obtain ⟨hs₂, hresSpan⟩ := mirrorRhsAsAtom_inv hs₁ hrhs
        cases rest with
        | cons next more =>
          have hNext : StmtSpansBind project next := hTail next List.mem_cons_self
          have hNextSpan : SurfaceSpanBinds project next.span := by
            cases next with
            | bind _ sp => exact hNext.2.2
            | ret _ sp => exact hNext.2
          exact surfaceRefusal_binds hNextSpan
        | nil =>
          cases hpair : mirrorRhsAsAtom rhs s₁ with
          | mk atom s₂ =>
            cases s₂ with
            | mk next bindings =>
              rw [hpair] at hs₂ hresSpan
              dsimp only at hs₂ hresSpan ⊢
              simp only [hpair]
              obtain ⟨hspans, hnames, hnodup⟩ := hs₂
              refine ⟨⟨fun b hb => hspans b (List.mem_reverse.mp hb), hretSpan, hresSpan⟩, ?_, ?_⟩
              · intro b hb
                have hbn := hnames b (List.mem_reverse.mp hb)
                cases hnm : b.name with
                | named _ => trivial
                | unnamed u =>
                  cases u with
                  | none => trivial
                  | some _ => rw [hnm] at hbn; exact hbn
              · rw [list_filterMap_reverse]
                exact nodup_reverse hnodup

private theorem prepareSurface0_inv {project : Project} {ast : Program} (purpose : Purpose)
    (hprog : ProgramSpansBind project ast) :
    match prepareSurface0 ast purpose with
    | .ok p => EarlyProgramSpansBind project p ∧ ValidBindingNames p.bindings
    | .error refusal => RefusalSpansBind project refusal := by
  rw [prepareSurface0_eq_mirror]
  obtain ⟨hnameSpan, hbodySpans, hcbSpan⟩ := hprog
  unfold mirrorPrepareSurface0
  letI : Decidable (Slice0Rules.EntryName ast.name) := inferInstanceAs (Decidable (ast.name = "main"))
  if hname : Slice0Rules.EntryName ast.name then
    simp only [hname, ↓reduceIte, Pure.pure, Except.pure, Bind.bind, Except.bind]
    have hinit : StateInv project [] (.mk 0 []) := by
      dsimp only [StateInv]
      exact ⟨(fun _ h => nomatch h), (fun _ h => nomatch h), List.nodup_nil⟩
    exact mirrorBody_inv ast.closeBrace hcbSpan ast.body [] (.mk 0 []) hinit hbodySpans
  else
    simp only [hname, ↓reduceIte, Bind.bind, Except.bind]
    exact surfaceRefusal_binds hnameSpan

/-! ## Section 3: Straight-line Slice 0 `CoreInput.WF` -/

private theorem range'_nodup (start len : Nat) : (List.range' start len).Nodup := by
  induction len generalizing start with
  | zero => exact List.nodup_nil
  | succ k ih =>
    rw [List.range'_succ]
    refine List.nodup_cons.mpr ⟨fun hm => ?_, ih (start + 1)⟩
    obtain ⟨i, _, heq⟩ := List.mem_range'.mp hm
    omega

private theorem range'_append_single (start len : Nat) :
    List.range' start len ++ [start + len] = List.range' start (len + 1) := by
  induction len generalizing start with
  | zero => simp
  | succ k ih =>
    rw [List.range'_succ, List.cons_append, List.range'_succ,
      show start + (k + 1) = (start + 1) + k by omega, ih (start + 1)]

private theorem nodup_map_of_inj {α β : Type} {f : α → β} (hinj : ∀ a b, f a = f b → a = b)
    {xs : List α} (h : xs.Nodup) : (xs.map f).Nodup := by
  induction xs with
  | nil => exact List.nodup_nil
  | cons x rest ih =>
    obtain ⟨hnotin, htail⟩ := List.nodup_cons.mp h
    refine List.nodup_cons.mpr ⟨fun hm => ?_, ih htail⟩
    obtain ⟨y, hy, heq⟩ := List.mem_map.mp hm
    exact hnotin (hinj y x heq ▸ hy)

private theorem lookup_isSome_of_mem_keys {κ α : Type} [DecidableEq κ] :
    ∀ (xs : AList κ α) {k : κ}, k ∈ List.map Prod.fst xs → ∃ v, AList.lookup xs k = some v
  | [], _, h => nomatch h
  | (a, v) :: rest, k, h => by
    if heq : a = k then
      exact ⟨v, by simp [AList.lookup, heq]⟩
    else
      rcases List.mem_cons.mp h with rfl | hrest
      · exact False.elim (heq rfl)
      · obtain ⟨w, hw⟩ := lookup_isSome_of_mem_keys rest hrest
        exact ⟨w, by simp [AList.lookup, heq, hw]⟩

private theorem zipIdx_map_snd {α : Type} (xs : List α) (start : Nat) :
    (xs.zipIdx start).map Prod.snd = List.range' start xs.length := by
  induction xs generalizing start with
  | nil => rfl
  | cons _ rest ih =>
    simp only [List.zipIdx, List.map_cons, List.length_cons, List.range'_succ, ih (start + 1)]

private def emitOriginEntry {α : Type} (siteOf : α → SiteId)
    (spanOf : α → ConcreteSpec.Surface0.Span) (item : α) (rel : FunctionRelativeKey) :
    SiteId × Origin :=
  (siteOf item, ⟨siteOf item, surfaceFileSpan (spanOf item), ⟨.function earlyEntry, rel⟩⟩)

private theorem mapSiblingKeys_map_fst {α : Type} (kind : ConstructKind) (name : α → ConstructName)
    (siteOf : α → SiteId) (spanOf : α → ConcreteSpec.Surface0.Span)
    (preceding : List KeyConstruct) (items : List α) :
    List.map Prod.fst (KeyConstruct.mapSiblingKeys kind name
      (emitOriginEntry siteOf spanOf) preceding items) = items.map siteOf := by
  induction items generalizing preceding with
  | nil => rfl
  | cons item rest ih =>
    simp only [KeyConstruct.mapSiblingKeys, List.map_cons, emitOriginEntry, ih]

private theorem mapSiblingKeys_mem_spec {α : Type} (kind : ConstructKind) (name : α → ConstructName)
    (siteOf : α → SiteId) (spanOf : α → ConcreteSpec.Surface0.Span)
    (preceding : List KeyConstruct) (items : List α) {site : SiteId} {origin : Origin}
    (hmem : (site, origin) ∈ KeyConstruct.mapSiblingKeys kind name
      (emitOriginEntry siteOf spanOf) preceding items) :
    ∃ item ∈ items, site = siteOf item ∧ origin.operation = site ∧
      origin.lexical = surfaceFileSpan (spanOf item) := by
  induction items generalizing preceding with
  | nil => cases hmem
  | cons item rest ih =>
    rcases List.mem_cons.mp hmem with hEq | htail
    · cases hEq
      exact ⟨item, List.mem_cons_self, rfl, rfl, rfl⟩
    · obtain ⟨it, hit, h1, h2, h3⟩ := ih _ htail
      exact ⟨it, List.mem_cons_of_mem _ hit, h1, h2, h3⟩

private theorem mapSiblingKeys_keys_spec {α : Type} (name : α → ConstructName)
    (siteOf : α → SiteId) (spanOf : α → ConcreteSpec.Surface0.Span)
    (preceding : List KeyConstruct) (items : List α)
    (hvalid : ∀ item ∈ items, match name item with
      | .named _ | .unnamed none => True
      | .unnamed (some _) => False)
    (hnodup : (items.filterMap (fun item => namedOf (name item))).Nodup) :
    let xs := KeyConstruct.mapSiblingKeys .binding name
      (emitOriginEntry siteOf spanOf) preceding items
    (List.map (fun e : SiteId × Origin => e.2.evidenceKey) xs).Nodup ∧
    ∀ k ∈ List.map (fun e : SiteId × Origin => e.2.evidenceKey) xs,
      (∃ n, k = (⟨.function earlyEntry, ⟨[⟨.binding, .named n⟩]⟩⟩ : StableKey) ∧
          n ∈ items.filterMap (fun item => namedOf (name item))) ∨
      (∃ ord, (preceding.filter (KeyConstruct.countsToward .binding)).length ≤ ord ∧
          k = (⟨.function earlyEntry, ⟨[⟨.binding, .ordinal ord⟩]⟩⟩ : StableKey)) := by
  induction items generalizing preceding with
  | nil => exact ⟨List.nodup_nil, fun _ hm => nomatch hm⟩
  | cons item rest ih =>
    have hitemValid := hvalid item List.mem_cons_self
    have hrestValid : ∀ x ∈ rest, match name x with
        | .named _ | .unnamed none => True
        | .unnamed (some _) => False :=
      fun x hx => hvalid x (List.mem_cons_of_mem _ hx)
    let root : KeyConstruct := ⟨.binding, name item, []⟩
    cases hnm : name item with
    | named n =>
      simp only [List.filterMap_cons, hnm, namedOf] at hnodup
      obtain ⟨hnNotIn, hrestNodup⟩ := List.nodup_cons.mp hnodup
      have hcnt : KeyConstruct.countsToward .binding root = false := by
        simp [root, KeyConstruct.countsToward, ConstructName.isUnnamed, hnm]
      have hlen : ((preceding ++ [root]).filter (KeyConstruct.countsToward .binding)).length =
          (preceding.filter (KeyConstruct.countsToward .binding)).length := by
        simp [List.filter_append, hcnt]
      obtain ⟨hrestKeyNodup, hrestKeys⟩ := ih (preceding ++ [root]) hrestValid hrestNodup
      have hheadKey : (⟨.function earlyEntry, root.key preceding⟩ : StableKey) =
          ⟨.function earlyEntry, ⟨[⟨.binding, .named n⟩]⟩⟩ := by
        simp [root, KeyConstruct.key, KeyConstruct.segment, KeyConstruct.segmentAtOrdinal, hnm]
      refine ⟨List.nodup_cons.mpr ⟨fun hmem => ?_, hrestKeyNodup⟩, ?_⟩
      · change (⟨.function earlyEntry, root.key preceding⟩ : StableKey) ∈ _ at hmem
        rw [hheadKey] at hmem
        rcases hrestKeys _ hmem with ⟨n', heq, hn'mem⟩ | ⟨ord, _, heq⟩
        · cases heq
          exact hnNotIn hn'mem
        · cases heq
      · intro k hk
        rcases List.mem_cons.mp hk with rfl | hkTail
        · exact .inl ⟨n, hheadKey, by simp only [List.filterMap_cons, hnm, namedOf]; exact List.mem_cons_self⟩
        · rcases hrestKeys k hkTail with ⟨n', heq, hn'mem⟩ | ⟨ord, hle, heq⟩
          · exact .inl ⟨n', heq, by simp only [List.filterMap_cons, hnm, namedOf]; exact List.mem_cons_of_mem _ hn'mem⟩
          · exact .inr ⟨ord, hlen ▸ hle, heq⟩
    | unnamed u =>
      cases u with
      | some _ =>
        rw [hnm] at hitemValid
        exact False.elim hitemValid
      | none =>
        simp only [List.filterMap_cons, hnm, namedOf] at hnodup
        have hcnt : KeyConstruct.countsToward .binding root = true := by
          simp [root, KeyConstruct.countsToward, ConstructName.isUnnamed, hnm]
        have hlen : ((preceding ++ [root]).filter (KeyConstruct.countsToward .binding)).length =
            (preceding.filter (KeyConstruct.countsToward .binding)).length + 1 := by
          simp [List.filter_append, hcnt]
        obtain ⟨hrestKeyNodup, hrestKeys⟩ := ih (preceding ++ [root]) hrestValid hnodup
        let baseOrd := (preceding.filter (KeyConstruct.countsToward .binding)).length
        have hheadKey : (⟨.function earlyEntry, root.key preceding⟩ : StableKey) =
            ⟨.function earlyEntry, ⟨[⟨.binding, .ordinal baseOrd⟩]⟩⟩ := by
          simp [root, baseOrd, KeyConstruct.key, KeyConstruct.segment, KeyConstruct.segmentAtOrdinal, hnm]
        refine ⟨List.nodup_cons.mpr ⟨fun hmem => ?_, hrestKeyNodup⟩, ?_⟩
        · change (⟨.function earlyEntry, root.key preceding⟩ : StableKey) ∈ _ at hmem
          rw [hheadKey] at hmem
          rcases hrestKeys _ hmem with ⟨n', heq, _⟩ | ⟨ord, hle, heq⟩
          · cases heq
          · cases heq
            rw [hlen] at hle
            exact Nat.lt_irrefl _ (Nat.lt_of_succ_le hle)
        · intro k hk
          rcases List.mem_cons.mp hk with rfl | hkTail
          · exact .inr ⟨baseOrd, Nat.le_refl _, hheadKey⟩
          · rcases hrestKeys k hkTail with ⟨n', heq, hn'mem⟩ | ⟨ord, hle, heq⟩
            · exact .inl ⟨n', heq, by simp only [List.filterMap_cons, hnm, namedOf]; exact hn'mem⟩
            · rw [hlen] at hle
              exact .inr ⟨ord, Nat.le_of_succ_le hle, heq⟩

private theorem machineBody_stmtOperations_spec {slice : Slice}
    {owners : AList ConcreteSpec.Var Own.Descriptor}
    {decls : Declarations} (fresh : Nat)
    (ending : Exec.Stmt ((sliceLanguage slice).instrumented owners decls))
    (rows : List LocatedStraightBinding) (start : Nat) :
    List.map Prod.fst (stmtOperations (StraightProgram.machineBody (slice := slice)
      (owners := owners) (decls := decls) fresh ending rows start)) =
      (List.range' start rows.length).map SiteId.mk ++ List.map Prod.fst (stmtOperations ending) ∧
    ∀ site op, (site, op) ∈ stmtOperations (StraightProgram.machineBody (slice := slice)
      (owners := owners) (decls := decls) fresh ending rows start) →
      (∃ e, op = .expression e) ∨ (site, op) ∈ stmtOperations ending := by
  induction rows generalizing start with
  | nil =>
    exact ⟨rfl, fun _ _ hm => .inr hm⟩
  | cons b rest ih =>
    obtain ⟨hfst, hops⟩ := ih (start + 1)
    simp only [StraightProgram.machineBody, stmtOperations,
      List.map_cons, List.length_cons, List.range'_succ, List.cons_append]
    refine ⟨congrArg (SiteId.mk start :: ·) hfst, fun site op hm => ?_⟩
    rcases List.mem_cons.mp hm with hEq | htail
    · cases hEq
      exact .inl ⟨_, rfl⟩
    · exact hops site op htail

/-! ### Reachable trapped-site bound for straight-line `Exec.Stmt` programs -/

private def StmtSitesBound {O : Exec.Operands} (bound : Nat) : Exec.Stmt O → Prop
  | .bind _ _ site => site.id ≤ bound
  | .ret _ site => site.id ≤ bound
  | .abort site => site.id ≤ bound
  | .seq s t => StmtSitesBound bound s ∧ StmtSitesBound bound t
  | _ => False

private def FrameSitesBound {O : Exec.Operands} (bound : Nat) : Exec.Frame O → Prop
  | .seq t => StmtSitesBound bound t
  | .scope _ _ [] => True
  | .functionEnd => True
  | _ => False

private def CtrlSitesBound {O : Exec.Operands} (bound : Nat) : Exec.Ctrl O → Prop
  | .exec s => StmtSitesBound bound s
  | .done => True
  | .exiting _ => True
  | .trapped _ site => site.id ≤ bound
  | .refused => True

private def ConfigSitesBound {O : Exec.Operands} (bound : Nat) (c : Exec.Config O) : Prop :=
  CtrlSitesBound bound c.ctrl ∧ ∀ f ∈ c.frames, FrameSitesBound bound f

private theorem machineBody_sitesBound {slice : Slice}
    {owners : AList ConcreteSpec.Var Own.Descriptor}
    {decls : Declarations} (fresh bound : Nat)
    (ending : Exec.Stmt ((sliceLanguage slice).instrumented owners decls))
    (hending : StmtSitesBound bound ending)
    (rows : List LocatedStraightBinding) (start : Nat)
    (hlen : start + rows.length ≤ bound) :
    StmtSitesBound bound (StraightProgram.machineBody (slice := slice)
      (owners := owners) (decls := decls) fresh ending rows start) := by
  induction rows generalizing start with
  | nil => exact hending
  | cons _ rest ih =>
    simp only [List.length_cons] at hlen
    exact ⟨by dsimp [StmtSitesBound]; omega, ih (start + 1) (by omega)⟩

private theorem exec_step_preserves_sitesBound {O : Exec.Operands} {P : Exec.Program O}
    {bound : Nat} {c c' : Exec.Config O} {l : Exec.Label O}
    (hstep : Exec.Step P c l c') (hc : ConfigSitesBound bound c) :
    ConfigSitesBound bound c' := by
  obtain ⟨hctrl, hframes⟩ := hc
  cases hstep with
  | silent hs =>
    cases c with
    | mk ctrl L st frames =>
      dsimp only at hctrl hframes hs
      cases ctrl with
      | exec stmt =>
        cases stmt with
        | bind x e site =>
          unfold Exec.step Exec.onRes at hs
          dsimp only at hs
          cases hev : O.eval L st e with
          | stuck => rw [hev] at hs; cases hs
          | trap kd =>
            rw [hev] at hs
            cases Option.some.inj hs
            exact ⟨hctrl, hframes⟩
          | ok pair =>
            rcases pair with ⟨v, st'⟩
            rw [hev] at hs
            cases hlife : O.life (.bind x) st' with
            | none => simp [hlife] at hs
            | some st'' =>
              simp only [hlife, Option.map_some, Option.some.injEq, Exec.Out.next.injEq] at hs
              subst hs
              exact ⟨trivial, hframes⟩
        | ret e site =>
          unfold Exec.step Exec.onRes at hs
          dsimp only at hs
          cases hev : O.eval L st e with
          | stuck => rw [hev] at hs; cases hs
          | trap kd =>
            rw [hev] at hs
            cases Option.some.inj hs
            exact ⟨hctrl, hframes⟩
          | ok pair =>
            rcases pair with ⟨v, st'⟩
            rw [hev] at hs
            cases Option.some.inj hs
            exact ⟨trivial, hframes⟩
        | abort site =>
          unfold Exec.step at hs
          cases Option.some.inj hs
          exact ⟨hctrl, hframes⟩
        | seq s t =>
          unfold Exec.step at hs
          cases Option.some.inj hs
          exact ⟨hctrl.1, fun f hf => by
            rcases List.mem_cons.mp hf with rfl | hf
            · exact hctrl.2
            · exact hframes f hf⟩
        | skip => exact False.elim hctrl
        | assign _ _ _ => exact False.elim hctrl
        | block _ _ => exact False.elim hctrl
        | defer _ _ _ => exact False.elim hctrl
        | cond _ _ _ _ => exact False.elim hctrl
        | loop _ _ _ _ _ => exact False.elim hctrl
        | brk _ => exact False.elim hctrl
        | cont _ => exact False.elim hctrl
        | call _ _ _ _ => exact False.elim hctrl
        | prim _ _ _ _ => exact False.elim hctrl
      | done =>
        cases frames with
        | nil => cases hs
        | cons f rest =>
          have hf := hframes f List.mem_cons_self
          have hrest : ∀ g ∈ rest, FrameSitesBound bound g :=
            fun g hg => hframes g (List.mem_cons_of_mem _ hg)
          cases f with
          | seq t =>
            cases Option.some.inj hs
            exact ⟨hf, hrest⟩
          | scope b dm ds =>
            cases ds with
            | cons _ _ => exact False.elim hf
            | nil =>
              unfold Exec.step at hs
              cases hdrop : Exec.dropOut O dm L st with
              | none => simp [hdrop] at hs
              | some st' =>
                simp only [hdrop, Option.map_some, Option.some.injEq, Exec.Out.next.injEq] at hs
                subst hs
                exact ⟨trivial, hrest⟩
          | functionEnd =>
            unfold Exec.step at hs
            cases hleave : O.life .leave st with
            | none => simp [hleave] at hs
            | some st' =>
              simp only [hleave, Option.map_some, Option.some.injEq, Exec.Out.next.injEq] at hs
              subst hs
              exact ⟨trivial, hrest⟩
          | test _ _ _ _ _ _ => exact False.elim hf
          | body _ _ _ _ _ => exact False.elim hf
          | resume _ => exact False.elim hf
          | ret _ _ => exact False.elim hf
      | exiting ex =>
        cases frames with
        | nil => cases hs
        | cons f rest =>
          have hf := hframes f List.mem_cons_self
          have hrest : ∀ g ∈ rest, FrameSitesBound bound g :=
            fun g hg => hframes g (List.mem_cons_of_mem _ hg)
          cases f with
          | seq _ =>
            cases Option.some.inj hs
            exact ⟨trivial, hrest⟩
          | scope b dm ds =>
            cases ds with
            | cons _ _ => exact False.elim hf
            | nil =>
              unfold Exec.step Exec.stepExit at hs
              cases hdrop : Exec.dropOut O dm L st with
              | none => simp [hdrop] at hs
              | some st' =>
                simp only [hdrop, Option.map_some, Option.some.injEq, Exec.Out.next.injEq] at hs
                subst hs
                exact ⟨trivial, hrest⟩
          | functionEnd =>
            unfold Exec.step Exec.stepExit at hs
            cases ex with
            | brk _ => cases hs
            | cont _ => cases hs
            | ret v =>
              cases hleave : O.life .leave st with
              | none => simp [hleave] at hs
              | some st' =>
                simp only [hleave, Option.map_some, Option.some.injEq, Exec.Out.next.injEq] at hs
                subst hs
                exact ⟨trivial, hrest⟩
          | test _ _ _ _ _ _ => exact False.elim hf
          | body _ _ _ _ _ => exact False.elim hf
          | resume _ => exact False.elim hf
          | ret _ _ => exact False.elim hf
      | trapped _ _ => cases hs
      | refused => cases hs
  | prim hreq _ _ =>
    exfalso
    cases c with
    | mk ctrl L st frames =>
      dsimp only at hctrl hframes hreq
      cases ctrl with
      | exec stmt =>
        cases stmt with
        | bind x e site =>
          unfold Exec.step Exec.onRes at hreq
          dsimp only at hreq
          cases hev : O.eval L st e with
          | stuck => rw [hev] at hreq; cases hreq
          | trap _ => rw [hev] at hreq; cases hreq
          | ok pair =>
            rw [hev] at hreq
            cases O.life (.bind x) pair.2 <;> simp at hreq
        | ret e site =>
          unfold Exec.step Exec.onRes at hreq
          dsimp only at hreq
          cases hev : O.eval L st e <;> rw [hev] at hreq <;> cases hreq
        | abort _ => cases hreq
        | seq _ _ => cases hreq
        | skip => exact False.elim hctrl
        | assign _ _ _ => exact False.elim hctrl
        | block _ _ => exact False.elim hctrl
        | defer _ _ _ => exact False.elim hctrl
        | cond _ _ _ _ => exact False.elim hctrl
        | loop _ _ _ _ _ => exact False.elim hctrl
        | brk _ => exact False.elim hctrl
        | cont _ => exact False.elim hctrl
        | call _ _ _ _ => exact False.elim hctrl
        | prim _ _ _ _ => exact False.elim hctrl
      | done =>
        cases frames with
        | nil => cases hreq
        | cons f rest =>
          have hf := hframes f List.mem_cons_self
          cases f with
          | seq _ => cases hreq
          | scope _ dm ds =>
            cases ds with
            | cons _ _ => exact False.elim hf
            | nil =>
              unfold Exec.step at hreq
              cases Exec.dropOut O dm L st <;> simp at hreq
          | functionEnd =>
            unfold Exec.step at hreq
            cases O.life .leave st <;> simp at hreq
          | test _ _ _ _ _ _ => exact False.elim hf
          | body _ _ _ _ _ => exact False.elim hf
          | resume _ => exact False.elim hf
          | ret _ _ => exact False.elim hf
      | exiting ex =>
        cases frames with
        | nil => cases hreq
        | cons f rest =>
          have hf := hframes f List.mem_cons_self
          cases f with
          | seq _ => cases hreq
          | scope _ dm ds =>
            cases ds with
            | cons _ _ => exact False.elim hf
            | nil =>
              unfold Exec.step Exec.stepExit at hreq
              cases Exec.dropOut O dm L st <;> simp at hreq
          | functionEnd =>
            unfold Exec.step Exec.stepExit at hreq
            cases ex with
            | brk _ => cases hreq
            | cont _ => cases hreq
            | ret _ => cases O.life .leave st <;> simp at hreq
          | test _ _ _ _ _ _ => exact False.elim hf
          | body _ _ _ _ _ => exact False.elim hf
          | resume _ => exact False.elim hf
          | ret _ _ => exact False.elim hf
      | trapped _ _ => cases hreq
      | refused => cases hreq

private theorem exec_steps_preserves_sitesBound {O : Exec.Operands} {P : Exec.Program O}
    {bound : Nat} {c state : Exec.Config O} {events : List O.Event}
    (hsteps : Exec.Steps P c events state) (hc : ConfigSitesBound bound c) :
    ConfigSitesBound bound state := by
  induction hsteps with
  | refl _ => exact hc
  | step hstep _ ih => exact ih (exec_step_preserves_sitesBound hstep hc)

private def StraightNamesValid (bindings : List LocatedStraightBinding) : Prop :=
  (∀ b ∈ bindings, match b.name with
    | .named _ | .unnamed none => True
    | .unnamed (some _) => False) ∧
  (bindings.filterMap (fun b => namedOf b.name)).Nodup

private theorem ending_ops_fst {slice : Slice} {owners : AList ConcreteSpec.Var Own.Descriptor}
    {decls : Declarations} (e : StraightEnd) (site : SiteId) :
    List.map Prod.fst (stmtOperations (e.machine (slice := slice) (owners := owners) (decls := decls) site)) =
      [site] := by
  cases e <;> rfl

private theorem ending_sitesBound {slice : Slice} {owners : AList ConcreteSpec.Var Own.Descriptor}
    {decls : Declarations} (e : StraightEnd) (site : SiteId) (bound : Nat) (h : site.id ≤ bound) :
    StmtSitesBound bound (e.machine (slice := slice) (owners := owners) (decls := decls) site) := by
  cases e <;> exact h

/-- Machine locations and arguments of any straight-line view: the binding names are valid and
every operation and ending location binds in the project. -/
private theorem straightView_wf {project : Project} (v : AdmissionView)
    (hops : ∀ b ∈ v.located.bindings, SurfaceSpanBinds project b.operationSpan)
    (hend : SurfaceSpanBinds project v.located.endSpan)
    (hnames : StraightNamesValid v.located.bindings) :
    CoreInput.LocationsWF (language := sliceLanguage v.slice) (CoreInput.ofPrepared project v rfl) ∧
    CoreInput.ArgumentsWF (language := sliceLanguage v.slice) (CoreInput.ofPrepared project v rfl) := by
  let sp : StraightProgram := v.located
  let n : Nat := sp.bindings.length
  have hspLen : sp.bindings.length = n := rfl
  have hrangeSucc : List.range' 0 n ++ [n] = List.range' 0 (n + 1) := by
    have h := range'_append_single 0 n
    rwa [Nat.zero_add] at h
  have horigFst : List.map Prod.fst v.execution.origins = (List.range' 0 (n + 1)).map SiteId.mk := by
    change List.map Prod.fst (sp.bindingOrigins ++ [sp.endingOrigin]) = _
    rw [List.map_append]
    have hbindFst : List.map Prod.fst sp.bindingOrigins = (List.range' 0 n).map SiteId.mk := by
      unfold StraightProgram.bindingOrigins
      have h1 := mapSiblingKeys_map_fst .binding (fun row : LocatedStraightBinding × Nat => row.1.name)
        (fun row => ⟨row.2⟩) (fun row => row.1.operationSpan) [] (sp.bindings.zipIdx 0)
      have h2 : (sp.bindings.zipIdx 0).map (fun row => SiteId.mk row.2) =
          (List.range' 0 n).map SiteId.mk := by
        rw [← hspLen, ← zipIdx_map_snd sp.bindings 0, List.map_map]
        rfl
      exact Eq.trans h1 h2
    rw [hbindFst]
    have hendFst : List.map Prod.fst [sp.endingOrigin] = [SiteId.mk n] := by
      change [⟨sp.bindings.length⟩] = [SiteId.mk n]
      rw [hspLen]
    rw [hendFst, ← List.map_singleton, ← List.map_append, hrangeSucc]
  have hopSpec := machineBody_stmtOperations_spec (slice := v.slice)
    (owners := v.execution.ownership) (decls := v.execution.declarations) sp.freshBase
    (sp.ending.machine (slice := v.slice) (owners := v.execution.ownership)
      (decls := v.execution.declarations) sp.endingOrigin.1) sp.bindings 0
  have hopsFlat : v.execution.operations =
      (stmtOperations (StraightProgram.machineBody (slice := v.slice)
        (owners := v.execution.ownership) (decls := v.execution.declarations) sp.freshBase
        (sp.ending.machine (slice := v.slice) (owners := v.execution.ownership)
          (decls := v.execution.declarations) sp.endingOrigin.1) sp.bindings 0)).map
      (fun pair => (pair.1, match pair.2 with
        | .expression e => CoreOperation.expression e
        | .call fn args => CoreOperation.call fn args
        | .primitive pr args => CoreOperation.primitive pr args
        | .abort => CoreOperation.abort)) := by
    unfold MachineProgram.operations AdmissionView.execution
    simp only [List.flatMap, List.map_cons, List.map_nil, List.flatten_cons, List.flatten_nil,
      List.append_nil]
    apply List.map_congr_left
    rintro ⟨_, op⟩ _
    cases op <;> rfl
  have hopFst : List.map Prod.fst v.execution.operations = (List.range' 0 (n + 1)).map SiteId.mk := by
    rw [hopsFlat, List.map_map]
    change List.map Prod.fst (stmtOperations _) = _
    rw [hopSpec.1, hspLen]
    have hendOps : List.map Prod.fst (stmtOperations (sp.ending.machine (slice := v.slice)
        (owners := v.execution.ownership) (decls := v.execution.declarations) sp.endingOrigin.1)) =
        [SiteId.mk n] := by
      exact ending_ops_fst _ _
    rw [hendOps, ← List.map_singleton, ← List.map_append, hrangeSucc]
  have hSiteMem : ∀ site : SiteId, site.id ≤ n → site ∈ List.map Prod.fst v.execution.origins := by
    intro site hle
    rw [horigFst]
    refine List.mem_map.mpr ⟨site.id, List.mem_range'.mpr ⟨site.id, by omega, by omega⟩, rfl⟩
  have hRangeNodup : ((List.range' 0 (n + 1)).map SiteId.mk).Nodup :=
    nodup_map_of_inj (fun _ _ h => congrArg SiteId.id h) (range'_nodup 0 (n + 1))
  have hKeysNodup : (List.map (fun entry : SiteId × Origin => entry.2.evidenceKey) v.execution.origins).Nodup := by
    change (List.map (fun entry : SiteId × Origin => entry.2.evidenceKey) (sp.bindingOrigins ++ [sp.endingOrigin])).Nodup
    rw [List.map_append, List.map_singleton]
    have hzipValid : ∀ item ∈ sp.bindings.zipIdx 0, match item.1.name with
        | .named _ | .unnamed none => True
        | .unnamed (some _) => False := by
      intro item hmem
      have hfstMem : item.1 ∈ sp.bindings := by
        have h1 : item.1 ∈ (sp.bindings.zipIdx 0).map Prod.fst := List.mem_map.mpr ⟨item, hmem, rfl⟩
        simpa [List.zipIdx_map_fst] using h1
      exact hnames.1 item.1 hfstMem
    have hzipFilter : (sp.bindings.zipIdx 0).filterMap (fun item => namedOf item.1.name) =
        sp.bindings.filterMap (fun b => namedOf b.name) := by
      have h1 : (sp.bindings.zipIdx 0).filterMap (fun item => namedOf item.1.name) =
          ((sp.bindings.zipIdx 0).map Prod.fst).filterMap (fun (b : LocatedStraightBinding) => namedOf b.name) := by
        rw [List.filterMap_map]; rfl
      rw [h1, List.zipIdx_map_fst]
    have hzipNodup : ((sp.bindings.zipIdx 0).filterMap (fun item => namedOf item.1.name)).Nodup :=
      hzipFilter ▸ hnames.2
    obtain ⟨hbindKeysNodup, hbindKeysShape⟩ :=
      mapSiblingKeys_keys_spec (fun row : LocatedStraightBinding × Nat => row.1.name)
        (fun row => ⟨row.2⟩) (fun row => row.1.operationSpan) [] (sp.bindings.zipIdx 0)
        hzipValid hzipNodup
    have hkind : (match v.located.ending with
        | .ret .. => ConstructKind.return | .abort => ConstructKind.abort) ≠ .binding := by
      cases v.located.ending <;> (intro h; cases h)
    refine List.nodup_append.mpr ⟨hbindKeysNodup, nodup_singleton _, fun a ha b hb => ?_⟩
    rcases List.mem_singleton.mp hb with rfl
    intro heq
    subst heq
    rcases hbindKeysShape _ ha with ⟨_, heq', _⟩ | ⟨_, _, heq'⟩ <;>
      (injections; rename_i hrel _ _ _
       have hk := congrArg (fun k => k.path.head?.map (·.kind)) hrel
       simp [KeyConstruct.key, KeyConstruct.segment, KeyConstruct.segmentAtOrdinal] at hk
       exact hkind hk)
  refine ⟨⟨?_, ?_, ?_, ?_, ?_, ?_⟩, ?_⟩
  · -- Origins keys Nodup
    change (List.map Prod.fst v.execution.origins).Nodup
    rw [horigFst]
    exact hRangeNodup
  · -- Operations keys Nodup
    change (List.map Prod.fst v.execution.operations).Nodup
    rw [hopFst]
    exact hRangeNodup
  · -- Evidence keys Nodup
    exact hKeysNodup
  · -- Every operation site looks up in origins
    intro site op hmem
    have hkey : site ∈ List.map Prod.fst v.execution.operations :=
      List.mem_map.mpr ⟨(site, op), hmem, rfl⟩
    rw [hopFst, ← horigFst] at hkey
    exact lookup_isSome_of_mem_keys v.execution.origins hkey
  · -- Every reachable trapped state has its site in origins
    intro state events kind site hsteps hfinal
    have hbodyBound : StmtSitesBound n
        (StraightProgram.machineBody (slice := v.slice)
          (owners := v.execution.ownership) (decls := v.execution.declarations) sp.freshBase
          (sp.ending.machine (slice := v.slice) (owners := v.execution.ownership)
            (decls := v.execution.declarations) sp.endingOrigin.1) sp.bindings 0) :=
      machineBody_sitesBound sp.freshBase n _ (ending_sitesBound _ _ _ (by
        change sp.bindings.length ≤ n
        omega)) sp.bindings 0 (by omega)
    have hinitBound : ConfigSitesBound n v.execution.initial := by
      unfold MachineProgram.initial MachineProgram.initial?
      cases hlk : AList.lookup v.execution.body.fns v.execution.entry with
      | none => exact ⟨trivial, fun _ hm => nomatch hm⟩
      | some fn =>
        have hfnEq : fn = ⟨[], .scalar (.int .u8), ⟨0⟩,
            StraightProgram.machineBody (slice := v.slice)
              (owners := v.execution.ownership) (decls := v.execution.declarations) sp.freshBase
              (sp.ending.machine (slice := v.slice) (owners := v.execution.ownership)
                (decls := v.execution.declarations) sp.endingOrigin.1) sp.bindings 0⟩ := by
          unfold AdmissionView.execution at hlk
          simp [AList.lookup] at hlk
          exact Option.some.inj hlk.symm
        subst hfnEq
        simp only [Bind.bind, Option.bind, List.isEmpty_nil, ↓reduceIte, Exec.enter, List.map_nil, List.zip_nil_left]
        have hopt : ∀ (x : Option v.execution.machine.Store),
            ConfigSitesBound n ((Option.map (fun st' =>
              ({ ctrl := .exec (StraightProgram.machineBody (slice := v.slice)
                  (owners := v.execution.ownership) (decls := v.execution.declarations) sp.freshBase
                  (sp.ending.machine (slice := v.slice) (owners := v.execution.ownership)
                    (decls := v.execution.declarations) sp.endingOrigin.1) sp.bindings 0),
                 locals := [], store := st',
                 frames := [.scope ⟨0⟩ [] [], .functionEnd] } : Exec.Config v.execution.machine)) x).getD
              { ctrl := .refused, locals := [], store := (sliceLanguage slice0).emptyStore, frames := [] }) := by
          intro x
          cases x with
          | none => exact ⟨trivial, fun _ hm => nomatch hm⟩
          | some st' =>
            refine ⟨hbodyBound, fun f hf => ?_⟩
            rcases List.mem_cons.mp hf with rfl | hf
            · trivial
            · rcases List.mem_cons.mp hf with rfl | hf
              · trivial
              · cases hf
        exact hopt _
    have hstateBound := exec_steps_preserves_sitesBound hsteps hinitBound
    cases state with
    | mk ctrl L st frames =>
      cases ctrl with
      | trapped kd s =>
        cases hfinal
        exact lookup_isSome_of_mem_keys v.execution.origins (hSiteMem site hstateBound.1)
      | done => cases frames <;> cases hfinal
      | exiting ex => cases ex <;> (cases frames <;> cases hfinal)
      | exec _ | refused => cases hfinal
  · -- Every origin binds in project with matching operation site
    intro site origin hmem
    change (site, origin) ∈ sp.bindingOrigins ++ [sp.endingOrigin] at hmem
    rcases List.mem_append.mp hmem with hbindMem | hendMem
    · obtain ⟨item, hitemMem, hsiteEq, hopEq, hlexEq⟩ :=
        mapSiblingKeys_mem_spec .binding (fun row : LocatedStraightBinding × Nat => row.1.name)
          (fun row => ⟨row.2⟩) (fun row => row.1.operationSpan) [] (sp.bindings.zipIdx 0) hbindMem
      have hfstMem : item.1 ∈ sp.bindings := by
        have h1 : item.1 ∈ (sp.bindings.zipIdx 0).map Prod.fst := List.mem_map.mpr ⟨item, hitemMem, rfl⟩
        simpa [List.zipIdx_map_fst] using h1
      exact ⟨hopEq.symm, hlexEq ▸ hops item.1 hfstMem⟩
    · rcases List.mem_singleton.mp hendMem with hEq
      cases hEq
      exact ⟨rfl, hend⟩
  · -- ArgumentsWF: every operation is an expression
    intro site op hmem
    change (site, op) ∈ v.execution.operations at hmem
    rw [hopsFlat] at hmem
    obtain ⟨⟨site', op'⟩, hmem', hpair⟩ := List.mem_map.mp hmem
    cases hpair
    rcases hopSpec.2 site' op' hmem' with ⟨e, rfl⟩ | hendMem
    · trivial
    · revert hendMem
      generalize sp.ending = e
      cases e <;> (intro hendMem; rcases List.mem_singleton.mp hendMem with hEq; cases hEq; trivial)

private theorem earlyProgram_coreInput_wf {project : Project} {p : EarlyProgram}
    (hspans : EarlyProgramSpansBind project p) (hnames : ValidBindingNames p.bindings) :
    CoreInput.WF (language := sliceLanguage slice0)
      (CoreInput.ofPrepared project (.zero p) rfl) := by
  let v : AdmissionView := .zero p
  let sp : StraightProgram := v.located
  have hvalid : StraightNamesValid sp.bindings := by
    refine ⟨fun b hb => ?_, ?_⟩
    · obtain ⟨b', hb', rfl⟩ := List.mem_map.mp hb
      exact hnames.1 b' hb'
    · change (List.filterMap (fun b : LocatedStraightBinding => namedOf b.name)
        (p.bindings.map fun b => (⟨.slice0 b.statement, b.operationSpan, b.declarationSpan,
          b.readSpans.map Prod.snd, b.name, none⟩ : LocatedStraightBinding))).Nodup
      rw [List.filterMap_map]
      exact hnames.2
  obtain ⟨hloc, hargs⟩ := straightView_wf v
    (fun b hb => by
      obtain ⟨b', hb', rfl⟩ := List.mem_map.mp hb
      exact (hspans.1 b' hb').1)
    hspans.2.1 hvalid
  refine ⟨hloc, hargs, ?_, ?_⟩
  -- DiagnosticLocationsWF: one operand slot per Core read
  · exact AdmissionView.zero_slotsWF p
  -- DiagnosticLocationsWF: every diagnostic span binds
  · intro loc hmem
    change loc ∈ sp.diagnosticSpans at hmem
    simp only [StraightProgram.diagnosticSpans, List.mem_append, List.mem_flatMap] at hmem
    rcases hmem with (((hdecls | hbindDecls) | hres) | ⟨sb, hsb, hloc⟩) | hctor
    · cases hdecls
    · obtain ⟨sb, hsb, rfl⟩ := List.mem_map.mp hbindDecls
      obtain ⟨b, hb, rfl⟩ := List.mem_map.mp hsb
      exact (hspans.1 b hb).2.1
    · have : loc = p.resultSpan := by
        simpa [sp, v, AdmissionView.located, StraightEnd.resultSpan] using hres
      subst this
      exact hspans.2.2
    · obtain ⟨b, hb, rfl⟩ := List.mem_map.mp hsb
      have hbSpans := hspans.1 b hb
      rcases b with ⟨⟨_, e⟩, opSpan, declSpan, opSpans, nm⟩
      cases e with
      | atom a =>
        simp only [LocatedBinding.readSpans, List.map_cons, List.map_nil,
          List.mem_singleton] at hloc
        subst hloc
        exact hbSpans.1
      | add l r =>
        rcases opSpans with ⟨ls, rs⟩
        simp only [LocatedBinding.readSpans, List.map_cons, List.map_nil, List.mem_cons,
          List.not_mem_nil, or_false] at hloc
        rcases hloc with rfl | rfl
        · exact hbSpans.2.2.1
        · exact hbSpans.2.2.2
    · obtain ⟨sb, hsb, hsp⟩ := List.mem_filterMap.mp hctor
      obtain ⟨b, -, rfl⟩ := List.mem_map.mp hsb
      cases hsp

/-! ## Section 4: `ProgramSpansBind` establishes `AdmissionInput.Ready slice0` -/

private theorem admissionInput_pending_prepare_eq (project : Project) (prog : Program)
    (purpose : Purpose) :
    (AdmissionInput.pending (language := sliceLanguage slice0) project (.zero prog) rfl).prepare purpose =
      match prepareSurface0 prog purpose with
      | .error issue => .error issue
      | .ok body => .ok (CoreInput.ofPrepared project (.zero body) rfl) :=
  AdmissionInput.prepare_pending_zero project prog rfl purpose

/-- Every Slice 0 surface program whose retained spans bind in `project` yields a
ready pending `AdmissionInput` for both eligibility and admission preparation modes:
successful preparation produces `CoreInput.WF`, and refused preparation carries
project-bound primary and related spans. -/
theorem programSpansBind_ready {project : Project} {prog : Program}
    (hspans : ProgramSpansBind project prog) :
    (AdmissionInput.pending (language := sliceLanguage slice0) project (.zero prog) rfl).Ready slice0 := by
  refine ⟨rfl, fun purpose => ?_⟩
  have hinv := prepareSurface0_inv (project := project) (ast := prog) purpose hspans
  rw [admissionInput_pending_prepare_eq]
  cases hprep : prepareSurface0 prog purpose with
  | ok p =>
    rw [hprep] at hinv
    exact earlyProgram_coreInput_wf hinv.1 hinv.2
  | error refusal =>
    rw [hprep] at hinv
    exact hinv

/-! ## Section 4b: located Slice 1 sources establish `AdmissionInput.Ready sliceOne` -/

/-- Every location the Slice 1 source retains binds in `project`. -/
def Surface1SpansBind (project : Project) (src : ConcreteSpec.Surface1.SourceProgram) : Prop :=
  ∀ s ∈ src.spans, SurfaceSpanBinds project s

/-- A prepared binding's operation, binder, operand slots and constructor name bind in `project`,
with one operand slot per Core read and a constructor name for a constructor. -/
private def BindingLocated (project : Project) (b : LocatedStraightBinding) : Prop :=
  SurfaceSpanBinds project b.operationSpan ∧ SurfaceSpanBinds project b.declarationSpan ∧
    (∀ sp ∈ b.operandSpans, SurfaceSpanBinds project sp) ∧
    (∀ sp, b.constructorSpan = some sp → SurfaceSpanBinds project sp) ∧ b.SlotsWF

private def State1Inv (project : Project) (scope : Scope) (s : State1) : Prop :=
  (∀ b ∈ s.bindings, BindingLocated project b) ∧
  (∀ b ∈ s.bindings, match b.name with
    | .named n => n.text ∈ scope.map Prod.fst
    | .unnamed none => True
    | .unnamed (some _) => False) ∧
  (s.bindings.filterMap (fun b => namedOf b.name)).Nodup

private theorem State1Inv.fresh {project : Project} {scope : Scope} {s : State1}
    (h : State1Inv project scope s) : State1Inv project scope s.fresh.2 := h

private theorem State1Inv.emit_unnamed {project : Project} {scope : Scope} {s : State1}
    (h : State1Inv project scope s) (statement : StraightBinding) {op decl : ConcreteSpec.Surface0.Span}
    {operands : List ConcreteSpec.Surface0.Span}
    (hop : SurfaceSpanBinds project op) (hdecl : SurfaceSpanBinds project decl)
    (hoperands : ∀ sp ∈ operands, SurfaceSpanBinds project sp)
    {constructor : Option ConcreteSpec.Surface0.Span}
    (hctor : ∀ sp, constructor = some sp → SurfaceSpanBinds project sp)
    (hslots : operands.length = statement.reads.length)
    (hcons : statement.constructs = true → constructor.isSome) :
    State1Inv project scope (s.emit statement op decl operands (.unnamed none) constructor) := by
  obtain ⟨hspans, hnames, hnodup⟩ := h
  refine ⟨fun b hb => ?_, fun b hb => ?_, ?_⟩
  · rcases List.mem_cons.mp hb with rfl | hb
    · exact ⟨hop, hdecl, hoperands, hctor, hslots, hcons⟩
    · exact hspans b hb
  · rcases List.mem_cons.mp hb with rfl | hb
    · trivial
    · exact hnames b hb
  · simpa [State1.emit, namedOf] using hnodup

private theorem State1Inv.widen {project : Project} {scope : Scope} {s : State1}
    (h : State1Inv project scope s) (entry : String × ConcreteSpec.Var) :
    State1Inv project (entry :: scope) s := by
  obtain ⟨hspans, hnames, hnodup⟩ := h
  refine ⟨hspans, fun b hb => ?_, hnodup⟩
  have := hnames b hb
  revert this
  generalize b.name = nm
  cases nm with
  | named n => intro hn; exact List.mem_cons_of_mem _ hn
  | unnamed l => cases l <;> exact id

private theorem State1Inv.emit_named {project : Project} {scope : Scope} {s : State1}
    (h : State1Inv project scope s) (statement : StraightBinding) (written : String)
    (x : ConcreteSpec.Var) (fresh : written ∉ scope.map Prod.fst)
    {op decl : ConcreteSpec.Surface0.Span} {operands : List ConcreteSpec.Surface0.Span}
    (hop : SurfaceSpanBinds project op) (hdecl : SurfaceSpanBinds project decl)
    (hoperands : ∀ sp ∈ operands, SurfaceSpanBinds project sp)
    {constructor : Option ConcreteSpec.Surface0.Span}
    (hctor : ∀ sp, constructor = some sp → SurfaceSpanBinds project sp)
    (hslots : operands.length = statement.reads.length)
    (hcons : statement.constructs = true → constructor.isSome) :
    State1Inv project ((written, x) :: scope)
      (s.emit statement op decl operands (.named ⟨written⟩) constructor) := by
  obtain ⟨hspans, hnames, hnodup⟩ := (h.widen (written, x))
  refine ⟨fun b hb => ?_, fun b hb => ?_, ?_⟩
  · rcases List.mem_cons.mp hb with rfl | hb
    · exact ⟨hop, hdecl, hoperands, hctor, hslots, hcons⟩
    · exact hspans b hb
  · rcases List.mem_cons.mp hb with rfl | hb
    · exact List.mem_cons_self
    · exact hnames b hb
  · simp only [State1.emit, List.filterMap_cons, namedOf]
    refine List.nodup_cons.mpr ⟨fun hmem => ?_, hnodup⟩
    obtain ⟨b, hb, hname⟩ := List.mem_filterMap.mp hmem
    have hin := h.2.1 b hb
    revert hin hname
    generalize b.name = nm
    cases nm with
    | named n =>
      intro hname hin
      have heq : n = ⟨written⟩ := Option.some.inj hname
      subst heq
      exact fresh hin
    | unnamed l => intro hname _; exact absurd hname (fun h => by cases h)

private theorem State1Inv.names_valid {project : Project} {scope : Scope} {s : State1}
    (h : State1Inv project scope s) : StraightNamesValid s.bindings.reverse := by
  refine ⟨fun b hb => ?_, ?_⟩
  · have := h.2.1 b (List.mem_reverse.mp hb)
    revert this
    generalize b.name = nm
    cases nm with
    | named _ => intro _; trivial
    | unnamed l => cases l <;> exact id
  · rw [List.filterMap_reverse]
    exact List.pairwise_reverse.mpr (h.2.2.imp fun hne => Ne.symm hne)

private theorem surfaceRefusal1_binds {project : Project} {issue : Surface0Issue}
    {span : ConcreteSpec.Surface0.Span} (hspan : SurfaceSpanBinds project span)
    (hissue : (match issue with
      | .unexpectedEntry s | .wildcard s | .fallthrough s | .unreachable s
      | .integerSuffix s | .unknownLocal _ s | .duplicateBinder _ s | .reservedBinder _ s => s) = span) :
    RefusalSpansBind project (.surface issue) :=
  surfaceRefusal_binds (hissue ▸ hspan)

private theorem coreRefusal1_binds {project : Project} {context : CoreContext}
    {span : ConcreteSpec.Surface0.Span} {reason : ConcreteSpec.Admission.Refusal}
    (hspan : SurfaceSpanBinds project span) :
    RefusalSpansBind project (.core context (surfaceFileSpan span) [] reason) :=
  ⟨hspan, fun _ hm => nomatch hm⟩

/-- A lowered operand whose operation, operand slots and constructor name bind in `project`. -/
private def Rhs1Located (project : Project) (rhs : Rhs1) : Prop :=
  SurfaceSpanBinds project rhs.span ∧ (∀ sp ∈ rhs.operands, SurfaceSpanBinds project sp) ∧
    ∀ sp, rhs.constructorSpan = some sp → SurfaceSpanBinds project sp

/-- A binding of a lowered constructor keeps the constructor's name. -/
private theorem rhs1_constructs_bind (rhs : Rhs1) (binder : ConcreteSpec.Binder) (ty : StraightType) :
    (StraightBinding.bind binder ty rhs.expr).constructs = true → rhs.constructorSpan.isSome := by
  rcases rhs with (⟨_⟩ | ⟨_, _, _⟩) | _ | _ <;> simp [StraightBinding.constructs, StraightBinding.rhs,
    Rhs1.expr, Rhs1.constructorSpan]

private theorem rhs1_constructs_destructure (rhs : Rhs1) (name : ConcreteSpec.Name) :
    (StraightBinding.destructure name rhs.expr).constructs = true → rhs.constructorSpan.isSome := by
  rcases rhs with (⟨_⟩ | ⟨_, _, _⟩) | _ | _ <;> simp [StraightBinding.constructs, StraightBinding.rhs,
    Rhs1.expr, Rhs1.constructorSpan]

private theorem Rhs1.bindTemp_inv {project : Project} {scope : Scope} {s : State1} {rhs : Rhs1}
    (h : State1Inv project scope s) (hr : Rhs1Located project rhs) :
    State1Inv project scope (rhs.bindTemp s).2 ∧ SurfaceSpanBinds project (rhs.bindTemp s).1.span :=
  ⟨h.fresh.emit_unnamed _ hr.1 hr.1 hr.2.1 hr.2.2 (rhs.operands_bind _ _) (rhs1_constructs_bind _ _ _),
    hr.1⟩

private theorem Rhs1.asAtom_inv {project : Project} {scope : Scope} {s : State1} {rhs : Rhs1}
    (h : State1Inv project scope s) (hr : Rhs1Located project rhs) :
    State1Inv project scope (rhs.asAtom s).2 ∧ SurfaceSpanBinds project (rhs.asAtom s).1.span := by
  unfold Rhs1.asAtom
  split
  · exact ⟨h, hr.1⟩
  · exact Rhs1.bindTemp_inv h hr

private theorem expr1_inv {project : Project} {scope : Scope} (e : ConcreteSpec.Surface1.Expr) :
    ∀ (s : State1), State1Inv project scope s → (∀ sp ∈ e.spans, SurfaceSpanBinds project sp) →
      match expr1 scope s e with
      | .ok (rhs, s') => State1Inv project scope s' ∧ Rhs1Located project rhs
      | .error r => RefusalSpansBind project r := by
  induction e with
  | integer n suffix span =>
    intro s hs he
    have hspan := he span (by simp [ConcreteSpec.Surface1.Expr.spans])
    cases suffix with
    | none => exact ⟨hs, hspan, by simpa [Rhs1.operands] using hspan, by simp [Rhs1.constructorSpan]⟩
    | some _ => exact surfaceRefusal1_binds hspan rfl
  | «local» name span =>
    intro s hs he
    have hspan := he span (by simp [ConcreteSpec.Surface1.Expr.spans])
    simp only [expr1_equation]
    cases scope.lookup name with
    | some x => exact ⟨hs, hspan, by simpa [Rhs1.operands] using hspan, by simp [Rhs1.constructorSpan]⟩
    | none => exact surfaceRefusal1_binds hspan rfl
  | move name keyword nameSpan =>
    intro s hs he
    have hspan := he nameSpan (by simp [ConcreteSpec.Surface1.Expr.spans])
    simp only [expr1_equation]
    cases scope.lookup name with
    | some x => exact ⟨hs, hspan, by simpa [Rhs1.operands] using hspan, by simp [Rhs1.constructorSpan]⟩
    | none => exact surfaceRefusal1_binds hspan rfl
  | construct name nameSpan extent =>
    intro s hs he
    refine ⟨hs, he extent (by simp [ConcreteSpec.Surface1.Expr.spans]), by simp [Rhs1.operands], ?_⟩
    intro sp hsp
    simp only [Rhs1.constructorSpan, Option.some.injEq] at hsp
    exact hsp ▸ he nameSpan (by simp [ConcreteSpec.Surface1.Expr.spans])
  | add left right site ihl ihr =>
    intro s hs he
    have hl : ∀ sp ∈ left.spans, SurfaceSpanBinds project sp :=
      fun sp h => he sp (by simp [ConcreteSpec.Surface1.Expr.spans, h])
    have hr : ∀ sp ∈ right.spans, SurfaceSpanBinds project sp :=
      fun sp h => he sp (by simp [ConcreteSpec.Surface1.Expr.spans, h])
    have hsite := he site (by simp [ConcreteSpec.Surface1.Expr.spans])
    have ihl := ihl s hs hl
    rw [expr1_equation]
    simp only [Bind.bind, Except.bind, Pure.pure, Except.pure]
    cases hL : expr1 scope s left with
    | error r => rw [hL] at ihl; exact ihl
    | ok pair =>
      obtain ⟨lhs, s₁⟩ := pair
      dsimp only
      rw [hL] at ihl
      obtain ⟨hs₁, hlspan⟩ := ihl
      have hA : State1Inv project scope
          (if right.materialized then lhs.bindTemp s₁ else lhs.asAtom s₁).2 ∧
          SurfaceSpanBinds project (if right.materialized then lhs.bindTemp s₁ else lhs.asAtom s₁).1.span := by
        split
        · exact Rhs1.bindTemp_inv hs₁ hlspan
        · exact Rhs1.asAtom_inv hs₁ hlspan
      have ihr := ihr _ hA.1 hr
      cases hR : expr1 scope (if right.materialized then lhs.bindTemp s₁ else lhs.asAtom s₁).2 right with
      | error r => rw [hR] at ihr; dsimp only; exact ihr
      | ok pair =>
        obtain ⟨rhs, s₂⟩ := pair
        rw [hR] at ihr
        dsimp only
        have hB := Rhs1.asAtom_inv ihr.1 ihr.2
        refine ⟨hB.1, hsite, fun sp hsp => ?_, by simp [Rhs1.constructorSpan]⟩
        simp only [Rhs1.operands, List.mem_cons, List.not_mem_nil, or_false] at hsp
        rcases hsp with rfl | rfl
        · exact hA.2
        · exact hB.2

private theorem Statement.span_mem_spans (st : ConcreteSpec.Surface1.Statement) :
    st.span ∈ st.spans := by
  cases st <;> simp [ConcreteSpec.Surface1.Statement.span, ConcreteSpec.Surface1.Statement.spans]

/-- What a successful Slice 1 body preparation establishes for readiness. -/
private def Prepared1Inv (project : Project) (declarations : List (ConcreteSpec.Name × ConcreteSpec.Surface0.Span))
    (p : StraightProgram) : Prop :=
  (∀ b ∈ p.bindings, BindingLocated project b) ∧
  SurfaceSpanBinds project p.endSpan ∧ StraightNamesValid p.bindings ∧ p.declarations = declarations ∧
  ∀ sp ∈ p.ending.resultSpan.toList, SurfaceSpanBinds project sp

private theorem body1_inv {project : Project} {decls : List String}
    {declarations : List (ConcreteSpec.Name × ConcreteSpec.Surface0.Span)} {context : CoreContext}
    {closeBrace : ConcreteSpec.Surface0.Span} (hclose : SurfaceSpanBinds project closeBrace) :
    ∀ (body : List ConcreteSpec.Surface1.Statement) (scope : Scope) (s : State1),
      State1Inv project scope s → (∀ st ∈ body, ∀ sp ∈ st.spans, SurfaceSpanBinds project sp) →
      match body1 decls declarations context closeBrace scope s body with
      | .ok p => Prepared1Inv project declarations p
      | .error r => RefusalSpansBind project r := by
  intro body
  induction body with
  | nil => intro scope s _ _; exact surfaceRefusal1_binds hclose rfl
  | cons st rest ih =>
    intro scope s hs hbody
    have hst : ∀ sp ∈ st.spans, SurfaceSpanBinds project sp := hbody st List.mem_cons_self
    have hrest : ∀ st ∈ rest, ∀ sp ∈ st.spans, SurfaceSpanBinds project sp :=
      fun st h => hbody st (List.mem_cons_of_mem _ h)
    cases st with
    | bind name tail rhs nameSpan rhsSpan span =>
      have hname := hst nameSpan (by simp [ConcreteSpec.Surface1.Statement.spans])
      have hrhs : ∀ sp ∈ rhs.spans, SurfaceSpanBinds project sp :=
        fun sp h => hst sp (by simp [ConcreteSpec.Surface1.Statement.spans, h])
      cases tail with
      | typed ty tySpan =>
        have hty := hst tySpan (by simp [ConcreteSpec.Surface1.Statement.spans,
          ConcreteSpec.Surface1.LetTail.spans])
        simp only [body1, body1Using, expr1Using_list, binderUsing_list, annotationUsing_list, State1.emitted_eq, Bind.bind, Except.bind]
        cases hB : binder decls scope name nameSpan with
        | error r =>
          unfold binder at hB
          split at hB
          · cases hB
          · split at hB
            · cases hB; exact surfaceRefusal1_binds hname rfl
            · split at hB
              · cases hB; exact surfaceRefusal1_binds hname rfl
              · cases hB
        | ok bound =>
          cases hT : annotation decls context s.bindings.length tySpan ty with
          | error r =>
            unfold annotation annotationUsing at hT
            split at hT
            · cases hT
            · split at hT
              · cases hT
              · cases hT; exact coreRefusal1_binds hty
            · cases hT; exact ⟨hty, fun _ hm => nomatch hm⟩
          | ok sty =>
            have he := expr1_inv rhs s hs hrhs
            cases hE : expr1 scope s rhs with
            | error r => rw [hE] at he; exact he
            | ok pair =>
              obtain ⟨lowered, s₁⟩ := pair
              rw [hE] at he
              obtain ⟨hs₁, hspan⟩ := he
              cases bound with
              | none =>
                exact ih scope _ (hs₁.emit_unnamed _ hspan.1 hname hspan.2.1 hspan.2.2
                  (lowered.operands_bind _ _) (rhs1_constructs_bind _ _ _)) hrest
              | some written =>
                have hfresh : written ∉ scope.map Prod.fst := by
                  unfold binder at hB
                  split at hB
                  · cases hB
                  · split at hB
                    · cases hB
                    · split at hB
                      · cases hB
                      · cases hB
                        rename_i hf _
                        intro hmem
                        exact (Classical.not_not.mp hf) (List.mem_append_right _ hmem)
                exact ih _ _ (hs₁.fresh.emit_named _ written _ hfresh hspan.1 hname hspan.2.1 hspan.2.2
                  (lowered.operands_bind _ _) (rhs1_constructs_bind _ _ _)) hrest
      | destructure close =>
        simp only [body1, body1Using, expr1Using_list, decide_eq_true_eq, Bind.bind, Except.bind]
        by_cases hd : name ∈ decls
        · simp only [hd, ↓reduceIte]
          have he := expr1_inv rhs s hs hrhs
          cases hE : expr1 scope s rhs with
          | error r => rw [hE] at he; exact he
          | ok pair =>
            obtain ⟨lowered, s₁⟩ := pair
            rw [hE] at he
            exact ih scope _ (he.1.emit_unnamed _ he.2.1 hname he.2.2.1 he.2.2.2
              (lowered.operands_destructure _) (rhs1_constructs_destructure _ _)) hrest
        · simp only [hd, ↓reduceIte, throw, throwThe, MonadExceptOf.throw]
          exact coreRefusal1_binds hname
    | ret value operand span =>
      have hspan := hst span (by simp [ConcreteSpec.Surface1.Statement.spans])
      have hv : ∀ sp ∈ value.spans, SurfaceSpanBinds project sp :=
        fun sp h => hst sp (by simp [ConcreteSpec.Surface1.Statement.spans, h])
      have he := expr1_inv value s hs hv
      simp only [body1, body1Using, expr1Using_list, ConcreteSpec.WorkM.reverse_result, Bind.bind, Except.bind]
      cases hE : expr1 scope s value with
      | error r => rw [hE] at he; exact he
      | ok pair =>
        obtain ⟨lowered, s₁⟩ := pair
        rw [hE] at he
        have ha := Rhs1.asAtom_inv he.1 he.2
        cases rest with
        | nil =>
          exact (show Prepared1Inv project declarations ⟨declarations,
              (lowered.asAtom s₁).2.bindings.reverse,
              .ret (lowered.asAtom s₁).1.atom (lowered.asAtom s₁).1.span, span⟩ from
            ⟨fun b hb => ha.1.1 b (List.mem_reverse.mp hb), hspan, ha.1.names_valid, rfl,
              by simpa [StraightEnd.resultSpan] using ha.2⟩)
        | cons next _ =>
          exact surfaceRefusal1_binds (hrest next List.mem_cons_self _ (Statement.span_mem_spans next)) rfl
    | call name site span =>
      have hsite := hst site (by simp [ConcreteSpec.Surface1.Statement.spans])
      simp only [body1, body1Using, ConcreteSpec.WorkM.reverse_result, Bind.bind, Except.bind]
      by_cases ha : name = "abort"
      · simp only [ha, ↓reduceIte, Pure.pure, Except.pure]
        cases rest with
        | nil =>
          exact (show Prepared1Inv project declarations ⟨declarations, s.bindings.reverse, .abort, site⟩ from
            ⟨fun b hb => hs.1 b (List.mem_reverse.mp hb), hsite, hs.names_valid, rfl,
              by simp [StraightEnd.resultSpan]⟩)
        | cons next _ =>
          exact surfaceRefusal1_binds (hrest next List.mem_cons_self _ (Statement.span_mem_spans next)) rfl
      · simp only [ha, ↓reduceIte, throw, throwThe, MonadExceptOf.throw]
        exact surfaceRefusal1_binds hsite rfl

private theorem declsChecked_inv {project : Project} {context : CoreContext} :
    ∀ (seen : ConcreteSpec.NameTrie Unit) (names : List String),
      seen.Represents (names.map ConcreteSpec.Name.mk) → ∀ (index : Nat) (decls : List ConcreteSpec.Surface1.Decl),
      (∀ d ∈ decls, SurfaceSpanBinds project d.nameSpan) →
      match declsChecked context seen index decls with
      | .ok () => True
      | .error r => RefusalSpansBind project r := by
  intro seen names represented index decls
  induction decls generalizing seen names index with
  | nil => intro _; trivial
  | cons d rest ih =>
    intro h
    by_cases hd : d.name ∈ names
    · simp only [declsChecked_cons context seen names represented, hd, ↓reduceIte]
      exact coreRefusal1_binds (h d List.mem_cons_self)
    · by_cases hu : UnreservedLocalName d.name
      · simp only [declsChecked_cons context seen names represented, hd, hu, ↓reduceIte]
        exact ih _ (d.name :: names) (represented.insert ⟨d.name⟩) (index + 1) (fun d' hd' => h d' (List.mem_cons_of_mem _ hd'))
      · simp only [declsChecked_cons context seen names represented, hd, hu, ↓reduceIte]
        exact coreRefusal1_binds (h d List.mem_cons_self)

private theorem prepareSurface1_inv {project : Project} {src : ConcreteSpec.Surface1.SourceProgram}
    (purpose : Purpose) (hspans : Surface1SpansBind project src) :
    match prepareSurface1 src purpose with
    | .ok p => Prepared1Inv project (src.decls.map fun d => (⟨d.name⟩, d.nameSpan)) p
    | .error r => RefusalSpansBind project r := by
  have hdecl : ∀ d ∈ src.decls, SurfaceSpanBinds project d.nameSpan := fun d hd =>
    hspans _ (by
      simp only [ConcreteSpec.Surface1.SourceProgram.spans, List.mem_append, List.mem_flatMap]
      exact .inl (.inl ⟨d, hd, by simp [ConcreteSpec.Surface1.Decl.spans]⟩))
  have hname : SurfaceSpanBinds project src.nameSpan :=
    hspans _ (by simp [ConcreteSpec.Surface1.SourceProgram.spans])
  have hclose : SurfaceSpanBinds project src.closeBrace :=
    hspans _ (by simp [ConcreteSpec.Surface1.SourceProgram.spans])
  have hbody : ∀ st ∈ src.body, ∀ sp ∈ st.spans, SurfaceSpanBinds project sp := fun st hst sp hsp =>
    hspans _ (by
      simp only [ConcreteSpec.Surface1.SourceProgram.spans, List.mem_append, List.mem_cons,
        List.mem_flatMap]
      exact .inl (.inr (.inr ⟨st, hst, hsp⟩)))
  simp only [prepareSurface1_eq, declarationOrigins_result, List.reverse_nil, List.nil_append]
  simp only [Bind.bind, Except.bind]
  have hr := declsChecked_inv (context := bodyContext src.body) .empty [] ConcreteSpec.NameTrie.represents_empty 0 src.decls hdecl
  cases hR : declsChecked (bodyContext src.body) .empty 0 src.decls with
  | error r => rw [hR] at hr; exact hr
  | ok _ =>
    by_cases hmain : src.name = "main"
    · have hentry : Slice0Rules.EntryName src.name := hmain
      simp only [hentry, ↓reduceIte, Pure.pure, Except.pure]
      exact body1_inv hclose src.body [] {}
        (by refine ⟨fun _ hm => ?_, fun _ hm => ?_, List.nodup_nil⟩ <;> cases hm) hbody
    · have hentry : ¬ Slice0Rules.EntryName src.name := hmain
      simp only [hentry, ↓reduceIte, throw, throwThe, MonadExceptOf.throw]
      exact surfaceRefusal1_binds hname rfl

/-- Every located Slice 1 program whose retained spans bind in `project` yields a ready pending
`AdmissionInput` in both preparation modes: successful preparation produces `CoreInput.WF`, and
refused preparation carries project-bound primary and related spans. -/
theorem surface1SpansBind_ready {project : Project} {src : ConcreteSpec.Surface1.SourceProgram}
    (hspans : Surface1SpansBind project src) :
    (AdmissionInput.pending (language := sliceLanguage sliceOne) project (.one src) rfl).Ready sliceOne := by
  refine ⟨rfl, fun purpose => ?_⟩
  have hinv := prepareSurface1_inv (project := project) purpose hspans
  have hstep : (AdmissionInput.pending (language := sliceLanguage sliceOne) project (.one src) rfl).prepare
      purpose = match prepareSurface1 src purpose with
        | .error issue => .error issue
        | .ok body => .ok (CoreInput.ofPrepared project (.one body) rfl) :=
    AdmissionInput.prepare_pending_one project src rfl purpose
  rw [hstep]
  cases hprep : prepareSurface1 src purpose with
  | error refusal =>
    rw [hprep] at hinv
    exact hinv
  | ok p =>
    rw [hprep] at hinv
    obtain ⟨hbind, hend, hnames, hdecls, hresult⟩ := hinv
    obtain ⟨hloc, hargs⟩ := straightView_wf (.one p) (fun b hb => (hbind b hb).1) hend hnames
    refine ⟨hloc, hargs, fun b hb => (hbind b hb).2.2.2.2, ?_⟩
    intro loc hmem
    change loc ∈ p.diagnosticSpans at hmem
    simp only [StraightProgram.diagnosticSpans, hdecls, List.map_map, List.mem_append,
      List.mem_flatMap] at hmem
    rcases hmem with (((hdeclMem | hbindMem) | hres) | ⟨b, hbMem, hop⟩) | hctor
    · obtain ⟨d, hdMem, rfl⟩ := List.mem_map.mp hdeclMem
      exact hspans _ (by
        simp only [ConcreteSpec.Surface1.SourceProgram.spans, List.mem_append, List.mem_flatMap]
        exact .inl (.inl ⟨d, hdMem, by simp [ConcreteSpec.Surface1.Decl.spans]⟩))
    · obtain ⟨b, hbMem, rfl⟩ := List.mem_map.mp hbindMem
      exact (hbind b hbMem).2.1
    · exact hresult loc hres
    · exact (hbind b hbMem).2.2.1 loc hop
    · obtain ⟨b, hbMem, hsp⟩ := List.mem_filterMap.mp hctor
      exact (hbind b hbMem).2.2.2.1 loc hsp

/-! ## Section 5: Choice-free standalone parser and elaborator stage validation -/

/-- The exact registered parser stage definition, independent of `PassFunctions` and
free of `Classical.choice`. Definitionally equal to `(registry passes).parser`. -/
def registeredParserStage (slice : Slice) :
    Stage TokenStream ParseRefusal (Parsed ((sliceGrammar slice).value (sliceGrammar slice).start)) :=
  { parserEntry (sliceParser slice) (sliceParser_nonExhausted slice) with
    inputInvariant := fun stream =>
      stream.parserView.WF ∧ TokensOrdered stream.parserView ∧ stream.source.slice = slice
    outputInvariant := Parsed.ElaborationDomain slice }

/-- Every accepted parse on a coordinate-valid, source-ordered token stream enters
`Parsed.ElaborationDomain slice`, proved using `earlyParser_elaborationDomain` and
`TokensOrdered` (`Pipeline.lean:42`) for Slice 0 and `SliceElaboration`'s explicit
`.unsupportedSlice` refusal for later slices. -/
theorem sliceParser_elaborationDomain {slice : Slice} {stream : TokenStream}
    {ast : Parsed ((sliceGrammar slice).value (sliceGrammar slice).start)}
    (hwf : stream.parserView.WF)
    (hord : TokensOrdered stream.parserView)
    (hslice : stream.source.slice = slice)
    (hrun : ((sliceParser slice).run stream.parserView).2 = some (.ok ast)) :
    Parsed.ElaborationDomain slice ast := by
  if h0 : slice = slice0 then
    subst h0
    obtain ⟨hentry, hsrc, tree, prog, htree, hdec, _, hspans⟩ :=
      earlyParser_elaborationDomain (sliceParser slice0) stream.parserView ast hslice hord hrun
    have hsurfDec : Concrete.Elab.surfaceProgram tree = some prog := hdec
    refine ⟨hentry, hsrc ▸ hslice, ⟨stream.parserView, hwf, hord, hrun⟩, ?_, ?_⟩
    · refine ⟨.ok (.pending ast.source.project (.zero prog) rfl), ?_⟩
      unfold SliceElaboration
      rw [dite_eq_left rfl]
      simp only [sliceGrammarStartShape, htree]
      exact ⟨prog, hsurfDec, rfl⟩
    · intro input hElab
      unfold SliceElaboration at hElab
      rw [dite_eq_left rfl] at hElab
      simp only [sliceGrammarStartShape, htree] at hElab
      obtain ⟨program, hdec', hok⟩ := hElab
      have hprogEq : prog = program := Option.some.inj (hsurfDec.symm.trans hdec')
      subst hprogEq
      have hinEq : AdmissionInput.pending ast.source.project (.zero prog) rfl = input :=
        Except.ok.inj hok
      subst hinEq
      exact programSpansBind_ready hspans
  else if h1 : slice = sliceOne then
    subst h1
    obtain ⟨hsrc, tree, prog, htree, hdec, hspans⟩ :=
      earlyParser_slice1_spansBind (sliceParser sliceOne) stream.parserView ast hslice hord hrun
    have hentry : Source.WF ast.source := hsrc ▸ parserView_entryFile_isSome hwf
    refine ⟨hentry, hsrc ▸ hslice, ⟨stream.parserView, hwf, hord, hrun⟩, ?_, ?_⟩
    · refine ⟨.ok (.pending ast.source.project (.one prog) rfl), ?_⟩
      unfold SliceElaboration
      rw [dite_eq_right h0, dite_eq_left rfl]
      simp only [sliceGrammarStartShape, htree]
      exact ⟨prog, hdec, rfl⟩
    · intro input hElab
      unfold SliceElaboration at hElab
      rw [dite_eq_right h0, dite_eq_left rfl] at hElab
      simp only [sliceGrammarStartShape, htree] at hElab
      obtain ⟨program, hdec', hok⟩ := hElab
      have hprogEq : prog = program := Option.some.inj (hdec.symm.trans hdec')
      subst hprogEq
      have hinEq : AdmissionInput.pending ast.source.project (.one prog) rfl = input :=
        Except.ok.inj hok
      subst hinEq
      exact surface1SpansBind_ready hspans
  else
    have hparses := (sliceParser_ok_iff slice stream.parserView ast).mp hrun
    have hsrc : ast.source = stream.parserView.source := hparses.1
    have hentry : Source.WF ast.source := hsrc ▸ parserView_entryFile_isSome hwf
    refine ⟨hentry, hsrc ▸ hslice, ⟨stream.parserView, hwf, hord, hrun⟩, ?_, ?_⟩
    · refine ⟨.error (.unsupportedSlice slice), ?_⟩
      unfold SliceElaboration
      rw [dite_eq_right h0, dite_eq_right h1]
    · intro input hElab
      unfold SliceElaboration at hElab
      rw [dite_eq_right h0, dite_eq_right h1] at hElab
      cases hElab

/-- Universal choice-free validation of the registered parser stage across every slice. -/
theorem registeredParserStage_validated (slice : Slice) :
    (registeredParserStage slice).Validated := by
  constructor
  · intro stream ast hin hrun
    have hrunSome : ((sliceParser slice).run stream.parserView).2 = some (.ok ast) :=
      (parserEntry_run_eq_ok_iff (sliceParser slice) (sliceParser_nonExhausted slice) stream ast).mp hrun
    exact ⟨sliceParser_elaborationDomain hin.1 hin.2.1 hin.2.2 hrunSome,
      hrunSome,
      (sliceParser_ok_iff slice stream.parserView ast).mp hrunSome,
      sliceParser_steps_le slice stream.parserView⟩
  · intro stream failure _ hrun
    have hrunSome : ((sliceParser slice).run stream.parserView).2 = some (.error failure) :=
      (parserEntry_run_eq_error_iff (sliceParser slice) (sliceParser_nonExhausted slice) stream failure).mp hrun
    exact ⟨hrunSome,
      parserEngine_error_sound (sliceParser slice) stream.parserView failure hrunSome,
      sliceParser_steps_le slice stream.parserView⟩

/-- Universal choice-free soundness (`Checks`) of the registered parser stage. -/
theorem registeredParserStage_checks (slice : Slice) :
    (registeredParserStage slice).Checks :=
  ⟨registeredParserStage_validated slice, fun _ _ _ _ => trivial⟩

/-- The exact registered elaborator stage wired to `Concrete.IntegratedCore.elaborate slice`,
independent of `PassFunctions` and free of `Classical.choice`. -/
def registeredElaboratorStage (slice : Slice) :
    Stage (Parsed ((sliceGrammar slice).value (sliceGrammar slice).start)) ElabRefusal
      (AdmissionInput (sliceLanguage slice)) where
  run := Concrete.IntegratedCore.elaborate slice
  kind := .directProof
  inputInvariant := Parsed.ElaborationDomain slice
  outputInvariant := (·.Ready slice)
  success ast input :=
    SliceElaboration slice ast.source.project (cast (sliceGrammarStartShape slice) ast.tree) (.ok input)
  refusal ast failure :=
    SliceElaboration slice ast.source.project (cast (sliceGrammarStartShape slice) ast.tree) (.error failure)

private theorem bool_rec_const_false {α : Type} {P : Prop} {t : P → α} {c : α}
    {b : Bool} (hb : b = false) (r : b.Reflects P) :
    @Bool.rec (fun x => x.Reflects P → α) (fun _ => c) t b r = c := by
  subst hb; rfl

private theorem elaborate_corresponds (slice : Slice)
    (ast : Parsed ((sliceGrammar slice).value (sliceGrammar slice).start))
    (domain : Parsed.ElaborationDomain slice ast) :
    SliceElaboration slice ast.source.project (cast (sliceGrammarStartShape slice) ast.tree)
      (Concrete.IntegratedCore.elaborate slice ast) := by
  obtain ⟨result, href⟩ := domain.2.2.2.1
  have hEq : Concrete.IntegratedCore.elaborate slice ast = result := by
    unfold Concrete.IntegratedCore.elaborate
    rw [ite_eq_left domain.2.1]
    unfold SliceElaboration at href
    if h0 : slice = slice0 then
      rw [dite_eq_left h0] at href
      cases hcast : cast (sliceGrammarStartShape slice) ast.tree with
      | inr _ =>
        rw [hcast] at href
        exact False.elim href
      | inl t =>
        rw [hcast] at href
        obtain ⟨prog, hdec, hres⟩ := href
        subst h0
        have htree : ast.tree = .inl t := hcast
        rw [← hres]
        have hstep : Concrete.IntegratedCore.elaborate slice0 ast =
            match Concrete.Elab.surfaceProgram t with
            | some program => .ok (.pending ast.source.project (.zero program) rfl)
            | none => .error (.invalidTree ast.source.entryFile) := by
          cases ast with
          | mk src tr =>
            dsimp only at htree
            subst htree
            exact Concrete.IntegratedCore.elaborate_slice0_inl src t domain.2.1
        unfold Concrete.IntegratedCore.elaborate at hstep
        rw [ite_eq_left domain.2.1] at hstep
        rw [← hcast, hstep, hdec]
    else if h1 : slice = sliceOne then
      rw [dite_eq_right h0, dite_eq_left h1] at href
      cases hcast : cast (sliceGrammarStartShape slice) ast.tree with
      | inr _ =>
        rw [hcast] at href
        exact False.elim href
      | inl t =>
        rw [hcast] at href
        obtain ⟨prog, hdec, hres⟩ := href
        subst h1
        have htree : ast.tree = .inl t := hcast
        rw [← hres]
        have hstep : Concrete.IntegratedCore.elaborate sliceOne ast =
            match decodeSurface1 t with
            | some program => .ok (.pending ast.source.project (.one program) rfl)
            | none => .error (.invalidTree ast.source.entryFile) := by
          cases ast with
          | mk src tr =>
            dsimp only at htree
            subst htree
            exact Concrete.IntegratedCore.elaborate_sliceOne_inl src t domain.2.1
        unfold Concrete.IntegratedCore.elaborate at hstep
        rw [ite_eq_left domain.2.1] at hstep
        rw [← hcast, hstep, hdec]
    else
      rw [dite_eq_right h0, dite_eq_right h1] at href
      rw [href]
      have h := Concrete.IntegratedCore.elaborate_unsupported ast domain.2.1 h0 h1
      unfold Concrete.IntegratedCore.elaborate at h
      rw [ite_eq_left domain.2.1] at h
      exact h
  rw [hEq]
  exact href

/-- Universal choice-free validation of the registered elaborator stage across every slice. -/
theorem registeredElaboratorStage_validated (slice : Slice) :
    (registeredElaboratorStage slice).Validated := by
  constructor
  · intro ast input domain ran
    have h := elaborate_corresponds slice ast domain
    change Concrete.IntegratedCore.elaborate slice ast = .ok input at ran
    rw [ran] at h
    exact ⟨domain.2.2.2.2 input h, h⟩
  · intro ast failure domain ran
    have h := elaborate_corresponds slice ast domain
    change Concrete.IntegratedCore.elaborate slice ast = .error failure at ran
    rwa [ran] at h

/-- Universal choice-free soundness (`Checks`) of the registered elaborator stage. -/
theorem registeredElaboratorStage_checks (slice : Slice) :
    (registeredElaboratorStage slice).Checks :=
  ⟨registeredElaboratorStage_validated slice, fun _ _ _ _ => trivial⟩

/-- Choice-free two-stage Parse → Elaborate pipeline soundness across every slice. -/
theorem parserElaboratorPipeline_sound (slice : Slice) :
    (Pipeline.next (registeredParserStage slice)
      (.next (registeredElaboratorStage slice) .done)).Sound :=
  ⟨.next (registeredParserStage_validated slice) (fun _ h => h)
      (.last (registeredElaboratorStage_validated slice)),
   ⟨fun _ _ _ _ => trivial, fun _ _ _ _ => trivial, trivial⟩⟩

/-! ## Section 6: Universal registered front-end validation (`Lex`, `Parse`, `Elaborate`) -/

/-- Universal validation of the registered lexer stage for any slice and profile when
wired to the lossless scanner `Concrete.Lex.lexStream`. Uses `Lexes.tokensOrdered`
(`Pipeline.lean:280`) to discharge `TokensOrdered stream.parserView` on the lexer→parser boundary. -/
theorem lexer_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (hLex : passes.lex = Concrete.Lex.lexStream) :
    (registry passes).lexer.Validated := by
  constructor
  · intro input stream hin hrun
    change passes.lex input = .ok stream at hrun
    rw [hLex] at hrun
    have hlexes : Lexes input stream := Concrete.Lex.Bridge.lexStream_lexes hrun
    exact ⟨⟨hlexes.2.1, Lexes.tokensOrdered hlexes, hlexes.1 ▸ hin.2⟩, hlexes⟩
  · intro input failure _ hrun
    change passes.lex input = .error failure at hrun
    rw [hLex] at hrun
    exact (Concrete.Lex.Bridge.lexStream_refuses input failure).mp hrun

/-- Universal soundness (`Stage.Sound passes .lexer`) for `Concrete.Lex.lexStream`. -/
theorem lexer_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (hLex : passes.lex = Concrete.Lex.lexStream) :
    Stage.Sound passes .lexer :=
  ⟨lexer_validated passes hLex, fun _ _ _ _ => trivial⟩

/-- Universal validation of the registered parser stage for any slice and profile. -/
theorem parser_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile) :
    (registry passes).parser.Validated :=
  registeredParserStage_validated slice

/-- Universal soundness (`Stage.Sound passes .parser`) for the registered `sliceParser`. -/
theorem parser_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile) :
    Stage.Sound passes .parser :=
  registeredParserStage_checks slice

/-- Universal validation of the registered elaborator stage for any slice and profile
when wired to `Concrete.IntegratedCore.elaborate slice`. -/
theorem elaborator_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (hElab : passes.elaborate = Concrete.IntegratedCore.elaborate slice) :
    (registry passes).elaborator.Validated :=
  Concrete.IntegratedCore.validated passes hElab

/-- Universal soundness (`Stage.Sound passes .elaborator`) for `Concrete.IntegratedCore.elaborate`. -/
theorem elaborator_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (hElab : passes.elaborate = Concrete.IntegratedCore.elaborate slice) :
    Stage.Sound passes .elaborator :=
  ⟨elaborator_validated passes hElab, fun _ _ _ _ => trivial⟩

/-- Combined universal front-end validation for all three registered front-end edges
(Lexer, Parser, Elaborator). -/
theorem frontend_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (hLex : passes.lex = Concrete.Lex.lexStream)
    (hElab : passes.elaborate = Concrete.IntegratedCore.elaborate slice) :
    (registry passes).lexer.Validated ∧
    (registry passes).parser.Validated ∧
    (registry passes).elaborator.Validated :=
  ⟨lexer_validated passes hLex, parser_validated passes, elaborator_validated passes hElab⟩

/-- Combined universal `Stage.Sound` across all three registered front-end edges. -/
theorem frontend_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (hLex : passes.lex = Concrete.Lex.lexStream)
    (hElab : passes.elaborate = Concrete.IntegratedCore.elaborate slice) :
    Stage.Sound passes .lexer ∧
    Stage.Sound passes .parser ∧
    Stage.Sound passes .elaborator :=
  ⟨lexer_sound passes hLex, parser_sound passes, elaborator_sound passes hElab⟩

/-- The three-stage registered front-end pipeline (`Source → TokenStream → Parsed → AdmissionInput`). -/
def frontendPipeline {slice : Slice} {profile : Profile} (passes : Passes slice profile) :
    Pipeline Source (AdmissionInput (sliceLanguage slice)) :=
  .next (registry passes).lexer
    (.next (registry passes).parser
      (.next (registry passes).elaborator .done))

/-- Universal validation of the three-stage registered front-end pipeline. -/
theorem frontendPipeline_validated {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (hLex : passes.lex = Concrete.Lex.lexStream)
    (hElab : passes.elaborate = Concrete.IntegratedCore.elaborate slice) :
    (frontendPipeline passes).Validated :=
  .next (lexer_validated passes hLex) (fun _ h => h)
    (.next (parser_validated passes) (fun _ h => h)
      (.last (elaborator_validated passes hElab)))

/-- Universal soundness (validation + trivial trust) of the three-stage registered front-end pipeline. -/
theorem frontendPipeline_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (hLex : passes.lex = Concrete.Lex.lexStream)
    (hElab : passes.elaborate = Concrete.IntegratedCore.elaborate slice) :
    (frontendPipeline passes).Sound :=
  ⟨frontendPipeline_validated passes hLex hElab,
   ⟨fun _ _ _ _ => trivial, fun _ _ _ _ => trivial, fun _ _ _ _ => trivial, trivial⟩⟩

/-- Composed end-to-end correspondence across Lex → Parse → Elaborate for any ready
input source on which the registered front-end pipeline succeeds. -/
theorem frontendPipeline_corresponds_of_ok {slice : Slice} {profile : Profile}
    (passes : Passes slice profile)
    (hLex : passes.lex = Concrete.Lex.lexStream)
    (hElab : passes.elaborate = Concrete.IntegratedCore.elaborate slice)
    {source : Source} {output : AdmissionInput (sliceLanguage slice)}
    (hReady : Source.WF source ∧ source.slice = slice)
    (hRun : (frontendPipeline passes).run source = .ok output) :
    (frontendPipeline passes).Corresponds source output :=
  let hSound := frontendPipeline_sound passes hLex hElab
  Pipeline.compose hSound.1 hSound.2 hReady hRun

end Concrete.Frontend.Validate
