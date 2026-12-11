import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.GrammarVocab
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.Surface0
import ConcreteSpec.Spec.Slice1Checker

/-!
# Slice 1 byte-to-Core admission

The lexical judgment is shared with slice 0. This surface boundary resolves written names into
numeric Core locals. Core rules depend only on those identities. Payload derivations interpret the slice-1
productions. Elaboration assigns local identities and operation sites in source order. Core
retains struct names and ownership, including for empty values.

Project version selection is a separate judgment. The exact TOML keys and schema await approval.
-/

namespace ConcreteSpec.Surface1
open Surface0 (Terminal Token Span Lexes intrinsicNames)
open Core (AList SiteId SourcePath)

/-- A written Slice 1 expression. Every leaf keeps the span of its written token. Grouping
parentheses add no node; their extent is carried by the derivation (`AtomDerives.group`). -/
inductive Expr where
  | integer (value : Nat) (suffix : Option IntTy) (span : Span)
  | local (name : String) (span : Span)
  /-- `name {}`: the constructor name and the extent from the name to the closing brace. -/
  | construct (name : String) (nameSpan : Span) (extent : Span)
  | move (name : String) (keyword : Span) (nameSpan : Span)
  | add (left right : Expr) (site : Span)
  deriving Repr

inductive LetTail where
  /-- `: ty`, keeping the written type token. -/
  | typed (ty : Ty) (tySpan : Span)
  /-- `{}` after the struct name; `close` is the written closing brace. -/
  | destructure (close : Span)
  deriving Repr

inductive Statement where
  /-- `let name tail = rhs;`: binder (or `_`) token, the exact extent of the written RHS,
  and the statement extent from `let` through `;`. -/
  | bind (name : String) (tail : LetTail) (rhs : Expr) (nameSpan : Span) (rhsSpan : Span)
      (span : Span)
  /-- `return rhs;`: the exact extent of the written operand and of the statement. -/
  | ret (rhs : Expr) (operand : Span) (span : Span)
  /-- `name();`: the callee token and the statement extent. -/
  | call (name : String) (site : Span) (span : Span)
  deriving Repr

def Statement.span : Statement → Span
  | .bind _ _ _ _ _ span | .ret _ _ span | .call _ _ span => span

/-- `struct name {}`: the declared name and the declaration extent. -/
structure Decl where
  name : String
  nameSpan : Span
  span : Span
  deriving Repr

structure SourceProgram where
  decls : List Decl
  name : String
  nameSpan : Span
  body : List Statement
  closeBrace : Span
  deriving Repr

/-- Declared struct names, in written order. -/
def SourceProgram.declNames (src : SourceProgram) : List String :=
  src.decls.map Decl.name

private def fixed (kind : Terminal) (span : Span) (plain : kind.IsFixed := by decide) : Token := ⟨.fixed kind plain, span⟩
private def named (name : String) (span : Span) : Token := ⟨.name name, span⟩

/-- The extent `first` through `last` of a written construct: `first`'s file and start
coordinates, `last`'s end (the Slice 0 `statementSpan` convention). -/
abbrev extent (first last : Span) : Span := Surface0.statementSpan first last

/- Every expression derivation carries the exact extent of its written tokens, including
grouping parentheses: the first token's start through the last token's end. -/
mutual
  inductive ExprDerives : List Token → Expr → Span → Prop
    | expr {head tail initial result first last} : AtomDerives head initial first →
        MoreDerives initial first tail result last → ExprDerives (head ++ tail) result last

  /-- `MoreDerives lhs lhsExtent tokens result resultExtent`: a left-folded `+` tail. -/
  inductive MoreDerives : Expr → Span → List Token → Expr → Span → Prop
    | nil (lhs : Expr) (span : Span) : MoreDerives lhs span [] lhs span
    | more {lhs lhsSpan rhs rhsSpan result resultSpan site head tail} :
        AtomDerives head rhs rhsSpan →
        MoreDerives (.add lhs rhs site) (extent lhsSpan rhsSpan) tail result resultSpan →
        MoreDerives lhs lhsSpan (fixed .plus site :: (head ++ tail)) result resultSpan

  inductive AtomDerives : List Token → Expr → Span → Prop
    | integer (value suffix span) :
        AtomDerives [⟨.integer value .decimal suffix, span⟩] (.integer value suffix span) span
    | local (name span) : AtomDerives [named name span] (.local name span) span
    | construct (name span lb rb) :
        AtomDerives [named name span, fixed .lbrace lb, fixed .rbrace rb]
          (.construct name span (extent span rb)) (extent span rb)
    | move (name keyword span) :
        AtomDerives [fixed .move_ keyword, named name span] (.move name keyword span)
          (extent keyword span)
    | group {inner e innerSpan} (lp rp) : ExprDerives inner e innerSpan →
        AtomDerives (fixed .lparen lp :: (inner ++ [fixed .rparen rp])) e (extent lp rp)
end

def u8 : Ty := .scalar (.int .u8)

inductive TypeDerives : Token → Ty → Prop
  | u8 (span) : TypeDerives (fixed .u8 span) u8
  | struct (name span) : TypeDerives (named name span) (.struct ⟨name⟩)

inductive LetTailDerives : List Token → LetTail → Prop
  | typed {token ty} (colon) : TypeDerives token ty →
      LetTailDerives [fixed .colon colon, token] (.typed ty token.span)
  | destructure (lb rb) : LetTailDerives [fixed .lbrace lb, fixed .rbrace rb] (.destructure rb)

inductive BodyDerives : List Token → List Statement → Prop
  | nil : BodyDerives [] []
  | ret {expr tail rhs operand rest} (keyword semi) : ExprDerives expr rhs operand →
      BodyDerives tail rest →
      BodyDerives ([fixed .return_ keyword] ++ expr ++ [fixed .semi semi] ++ tail)
        (.ret rhs operand (extent keyword semi) :: rest)
  | bind {head expr tail name binder rhs rhsSpan rest} (keyword nameSpan eq semi) :
      LetTailDerives head binder → ExprDerives expr rhs rhsSpan → BodyDerives tail rest →
      BodyDerives ([fixed .let_ keyword, named name nameSpan] ++ head ++ [fixed .equal eq] ++
        expr ++ [fixed .semi semi] ++ tail)
        (.bind name binder rhs nameSpan rhsSpan (extent keyword semi) :: rest)
  | wildcard {token expr tail ty rhs rhsSpan rest} (keyword mark colon eq semi) :
      TypeDerives token ty → ExprDerives expr rhs rhsSpan → BodyDerives tail rest →
      BodyDerives ([fixed .let_ keyword, fixed .wildcard mark, fixed .colon colon, token,
        fixed .equal eq] ++ expr ++ [fixed .semi semi] ++ tail)
        (.bind "_" (.typed ty token.span) rhs mark rhsSpan (extent keyword semi) :: rest)
  | call {name tail rest} (site lp rp semi) : BodyDerives tail rest →
      BodyDerives ([named name site, fixed .lparen lp, fixed .rparen rp, fixed .semi semi] ++ tail)
        (.call name site (extent site semi) :: rest)

inductive DeclsDerive : List Token → List Decl → Prop
  | nil : DeclsDerive [] []
  | cons {tokens decls} (name keyword nameSpan lb rb) : DeclsDerive tokens decls →
      DeclsDerive ([fixed .struct_ keyword, named name nameSpan, fixed .lbrace lb,
        fixed .rbrace rb] ++ tokens) (⟨name, nameSpan, extent keyword rb⟩ :: decls)

inductive Derives : List Token → SourceProgram → Prop
  | program {declTokens body decls statements} (name keyword nameSpan lp rp arrow ty lb rb) :
      DeclsDerive declTokens decls → BodyDerives body statements →
      Derives (declTokens ++ [fixed .fn keyword, named name nameSpan, fixed .lparen lp,
        fixed .rparen rp, fixed .arrow arrow, fixed .u8 ty, fixed .lbrace lb] ++
        body ++ [fixed .rbrace rb]) ⟨decls, name, nameSpan, statements, rb⟩

/-! ## Retained locations

Every location the decoded program keeps, and the exact-extent law: each derived extent runs
from its first written token's start to its last written token's end. -/

def Expr.spans : Expr → List Span
  | .integer _ _ span | .local _ span => [span]
  | .construct _ nameSpan extent => [nameSpan, extent]
  | .move _ keyword nameSpan => [keyword, nameSpan]
  | .add left right site => left.spans ++ right.spans ++ [site]

def LetTail.spans : LetTail → List Span
  | .typed _ tySpan => [tySpan]
  | .destructure close => [close]

def Statement.spans : Statement → List Span
  | .bind _ tail rhs nameSpan rhsSpan span => nameSpan :: tail.spans ++ rhs.spans ++ [rhsSpan, span]
  | .ret rhs operand span => rhs.spans ++ [operand, span]
  | .call _ site span => [site, span]

def Decl.spans (decl : Decl) : List Span := [decl.nameSpan, decl.span]

/-- Every location retained by a decoded program, in written order. -/
def SourceProgram.spans (src : SourceProgram) : List Span :=
  src.decls.flatMap Decl.spans ++ src.nameSpan :: src.body.flatMap Statement.spans ++
    [src.closeBrace]

/-- The written extent of a nonempty token sequence. -/
def tokensExtent (tokens : List Token) : Option Span := do
  let first ← tokens.head?
  let last ← tokens.getLast?
  return extent first.span last.span

theorem extent_self (span : Span) : extent span span = span := rfl

theorem extent_extent (a b c : Span) : extent (extent a b) c = extent a c := rfl

private theorem getLast?_cons_append {α : Type} (a : α) (xs ys : List α) {x : α}
    (h : xs.getLast? = some x) :
    (a :: (xs ++ ys)).getLast? = some (ys.getLast?.getD x) := by
  rw [List.getLast?_cons, List.getLast?_append, h]
  cases ys.getLast? <;> rfl

mutual
  theorem ExprDerives.extent_exact : ∀ {tokens : List Token} {e : Expr} {span : Span},
      ExprDerives tokens e span → tokensExtent tokens = some span
    | _, _, _, .expr (head := head) (tail := tail) hAtom hMore => by
      have ha := AtomDerives.extent_exact hAtom
      have hm := MoreDerives.extent_exact hMore
      unfold tokensExtent at ha ⊢
      cases hh : head.head? with
      | none => rw [hh] at ha; cases ha
      | some first =>
        cases hl : head.getLast? with
        | none => rw [hh, hl] at ha; cases ha
        | some last =>
          rw [hh, hl] at ha
          cases Option.some.inj ha
          rw [List.head?_append, hh, List.getLast?_append, hl, hm]
          cases tail.getLast? <;> rfl

  /-- A `+` tail ends at its last written token, or where its left operand ends. -/
  theorem MoreDerives.extent_exact : ∀ {lhs : Expr} {lhsSpan : Span} {tokens : List Token}
      {result : Expr} {span : Span}, MoreDerives lhs lhsSpan tokens result span →
      span = extent lhsSpan ((tokens.getLast?.map Token.span).getD lhsSpan)
    | _, _, _, _, _, .nil _ _ => rfl
    | _, lhsSpan, _, _, _, .more (head := head) (tail := tail) (rhsSpan := rhsSpan) hAtom hMore => by
      have ha := AtomDerives.extent_exact hAtom
      have hm := MoreDerives.extent_exact hMore
      unfold tokensExtent at ha
      cases hh : head.head? with
      | none => rw [hh] at ha; cases ha
      | some first =>
        cases hl : head.getLast? with
        | none => rw [hh, hl] at ha; cases ha
        | some last =>
          rw [hh, hl] at ha
          cases Option.some.inj ha
          rw [hm, getLast?_cons_append _ _ _ hl]
          cases tail.getLast? <;> rfl

  theorem AtomDerives.extent_exact : ∀ {tokens : List Token} {e : Expr} {span : Span},
      AtomDerives tokens e span → tokensExtent tokens = some span
    | _, _, _, .integer .. | _, _, _, .local .. | _, _, _, .construct .. | _, _, _, .move .. => rfl
    | _, _, _, .group (inner := inner) lp rp _ => by
      unfold tokensExtent
      simp only [List.head?_cons, List.getLast?_cons, List.getLast?_append, Option.some_or,
        Option.getD_some]
      rfl
end

/-! ## Written diagnostic slots

Statement-order site numbering from written syntax, in the `Slice0Source.operandSlots`
convention. Each Core statement the written program emits occupies one slot, in emission
order. An operand other than an integer or a local read (an addition, a move or a
constructor) is materialized into a temporary of its own. A scalar left operand takes a slot of
its own when its right sibling is materialized, because it is materialized before the right
operand is lowered. A move or constructor operand of an addition is always refused by Core
typing or read modes; its slot keeps those refusals in written order. An addition's site is the slot
of the statement that performs it, and a call's site is the slot after every statement emitted
before it. Preparation (`prepareSurface1`) is specified against these slots. -/

def Expr.compound : Expr → Bool
  | .add .. => true
  | _ => false

/-- An operand that is materialized into a temporary: anything but an integer or a local read. -/
def Expr.materialized : Expr → Bool
  | .integer .. | .local .. => false
  | _ => true

/-- Slots occupied by an expression used as an operand. -/
def operandSlots : Expr → Nat
  | .add left right _ =>
    operandSlots left + (if !left.materialized && right.materialized then 1 else 0) +
      operandSlots right + 1
  | .move .. | .construct .. => 1
  | _ => 0

/-- Slots taken before the right operand of `left + right` starts. -/
def leftSlots (left right : Expr) : Nat :=
  operandSlots left + (if !left.materialized && right.materialized then 1 else 0)

/-- A binding emits its own statement; a compound right-hand side is that statement. -/
def bindingSlots (rhs : Expr) : Nat :=
  if rhs.compound then operandSlots rhs else 1

/-- The written additions of an operand starting at slot `position`, each with its slot and
operator token, in emission order. -/
def exprSites (position : Nat) : Expr → List (Nat × Span)
  | .add left right site =>
    exprSites position left ++ exprSites (position + leftSlots left right) right ++
      [(position + leftSlots left right + operandSlots right, site)]
  | _ => []

/-- The written trap sites of a body in statement order: every addition at its slot and every
call at the slot after the statements emitted before it. -/
def bodySites (position : Nat) : List Statement → List (Nat × Span)
  | [] => []
  | .bind _ _ rhs _ _ _ :: rest => exprSites position rhs ++ bodySites (position + bindingSlots rhs) rest
  | .ret rhs _ _ :: rest => exprSites position rhs ++ bodySites (position + operandSlots rhs) rest
  | .call _ site _ :: rest => (position, site) :: bodySites position rest

/-- The written trap sites of a program, numbered from slot 0. -/
def SourceProgram.writtenSites (src : SourceProgram) : List (Nat × Span) :=
  bodySites 0 src.body

theorem operandSlots_add (left right : Expr) (site : Span) :
    operandSlots (.add left right site) = leftSlots left right + operandSlots right + 1 := rfl

/-- Every site of an operand lies in the operand's own slots, and sites are allocated in
strictly increasing slot order. -/
theorem exprSites_slots (position : Nat) (e : Expr) :
    (∀ p ∈ exprSites position e, position ≤ p.1 ∧ p.1 < position + operandSlots e) ∧
      ((exprSites position e).map Prod.fst).Pairwise (· < ·) := by
  induction e generalizing position with
  | add left right site ihl ihr =>
    obtain ⟨hlb, hls⟩ := ihl position
    obtain ⟨hrb, hrs⟩ := ihr (position + leftSlots left right)
    have hleft : leftSlots left right = operandSlots left + _ := rfl
    refine ⟨?_, ?_⟩
    · intro p hp
      simp only [exprSites, List.mem_append, List.mem_singleton] at hp
      rw [operandSlots_add]
      rcases hp with (hp | hp) | rfl
      · have := hlb p hp; rw [hleft]; omega
      · have := hrb p hp; omega
      · dsimp only; omega
    · simp only [exprSites, List.map_append, List.map_cons, List.map_nil]
      refine List.pairwise_append.mpr ⟨List.pairwise_append.mpr ⟨hls, hrs, ?_⟩,
        List.pairwise_singleton _ _, ?_⟩
      · intro a ha b hb
        obtain ⟨p, hp, rfl⟩ := List.mem_map.mp ha
        obtain ⟨q, hq, rfl⟩ := List.mem_map.mp hb
        have := hlb p hp; have := hrb q hq; rw [hleft] at *; omega
      · intro a ha b hb
        rw [List.mem_singleton] at hb
        subst hb
        rcases List.mem_append.mp ha with ha | ha
        · obtain ⟨p, hp, rfl⟩ := List.mem_map.mp ha
          have := hlb p hp; rw [hleft]; omega
        · obtain ⟨p, hp, rfl⟩ := List.mem_map.mp ha
          have := hrb p hp; omega
  | _ => exact ⟨by simp [exprSites], by simp [exprSites]⟩

/-- PAT-5, TYPE-7 and Q8.2 (OD65): a destructured or constructed struct in Slice 1
must name a struct declared in the program's struct declarations.
Decision: Q8.2, OD65, docs/decisions.md#decided-2026-11-28-refusal-precedence. -/
def StructDeclared (input : Decls × Name) : Prop :=
  (findDecl input.1 input.2).isSome = true

instance (input : Decls × Name) : Decidable (StructDeclared input) := by
  unfold StructDeclared
  infer_instance

def structDeclaredRule : Core.RuleId := ⟨``StructDeclared, 1⟩

theorem structDeclared_surface_iff (decls : List String) (name : String) :
    StructDeclared (decls.map fun n => StructDecl.mk ⟨n⟩ false [], ⟨name⟩) ↔ name ∈ decls := by
  unfold StructDeclared findDecl
  induction decls with
  | nil => simp
  | cons d ds _ =>
    simp only [List.map_cons, List.find?_cons, List.mem_cons]
    by_cases h : name = d
    · subst h; simp
    · have hne : ((StructDecl.mk ⟨d⟩ false []).name == ⟨name⟩) = false := by
        simp [Ne.symm h]
      simp [hne, h]

end ConcreteSpec.Surface1

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.fixed.congr_simp
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.Decl.spans.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.Expr.spans.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.LetTail.spans.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.SourceProgram.spans.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.Statement.spans.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.Statement.span.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.Expr.compound.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.Expr.materialized.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.Expr.materialized._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.bindingSlots.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.bodySites.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.bodySites.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.operandSlots.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.operandSlots.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.operandSlots._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface1.SourceProgram.declNames.eq_1
