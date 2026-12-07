import Lean

/-! Standalone Slice 0 corpus generator. The indexed tree is generated input data,
never a witness for a compiler or specification judgment. -/
namespace Slice0Fuzz

set_option autoImplicit false

/-- A replay key is independent of campaign length and traversal order. -/
structure Seed where
  campaign : UInt64
  index : Nat
  deriving BEq, Repr

def Seed.text (s : Seed) : String := s!"slice0-v1:{s.campaign}:{s.index}"

def Seed.parse (text : String) : Option Seed := do
  let ["slice0-v1", campaign, index] := text.splitOn ":" | none
  let c ← campaign.toNat?
  let i ← index.toNat?
  if c >= 2^64 || i >= 2^64 then none else pure ()
  let seed : Seed := ⟨c.toUInt64, i⟩
  if seed.text == text then some seed else none

private def mix (word : UInt64) : UInt64 :=
  let a := (word ^^^ (word >>> 30)) * 0xbf58476d1ce4e5b9
  let b := (a ^^^ (a >>> 27)) * 0x94d049bb133111eb
  b ^^^ (b >>> 31)

/-- SplitMix64 with explicit wrapping arithmetic. Modulo biases choices slightly. -/
abbrev Gen := StateM UInt64

private def pick (bound : Nat) : Gen Nat := do
  let word ← modifyGet fun word =>
    let next := word + 0x9e3779b97f4a7c15
    (mix next, next)
  return word.toNat % bound

inductive Expr (scope : Nat) where
  | lit (value : UInt8)
  | var (index : Fin scope)
  | add (lhs rhs : Expr scope)
  deriving Inhabited

inductive Program : Nat → Type where
  | ret {scope : Nat} (value : Expr scope) : Program scope
  | bind {scope : Nat} (rhs : Expr scope) (rest : Program (scope + 1)) : Program scope

/-- Oldest local first. Adding a binding leaves the existing indices unchanged. -/
private def liftSubst {n m : Nat} (subst : Fin n → Expr m) (weaken : Expr m → Expr (m+1))
    (localIndex : Fin (n+1)) : Expr (m+1) :=
  if h : localIndex.val < n then weaken (subst ⟨localIndex.val, h⟩)
  else .var ⟨m, Nat.lt_succ_self m⟩

def Expr.subst {n m : Nat} (replace : Fin n → Expr m) : Expr n → Expr m
  | .lit value => .lit value
  | .var index => replace index
  | .add lhs rhs => .add (lhs.subst replace) (rhs.subst replace)

def Program.subst {n m : Nat} (replace : Fin n → Expr m) : Program n → Program m
  | .ret value => .ret (value.subst replace)
  | .bind rhs rest =>
    .bind (rhs.subst replace) (rest.subst (liftSubst replace (Expr.subst fun i => .var i.castSucc)))

def Expr.reads {n : Nat} : Expr n → List Nat
  | .lit _ => []
  | .var index => [index.val]
  | .add lhs rhs => lhs.reads ++ rhs.reads

def Program.reads {n : Nat} : Program n → List Nat
  | .ret value => value.reads
  | .bind rhs rest => rhs.reads ++ rest.reads

/-- Slice 0 also checks that each binding is used. A variable can first be read in
a later RHS or in the return expression. The Fin indices already enforce scope. -/
def Program.allUsed {n : Nat} : Program n → Bool
  | .ret _ => true
  | .bind _ rest => rest.reads.contains n && rest.allUsed

structure Layout where
  crlf : Bool := false
  comment : Bool := false
  groupLeft : Bool := false
  contextualName : Bool := false
  deriving Inhabited, BEq

private def Layout.name (layout : Layout) (index : Nat) : String :=
  if index == 0 && layout.contextualName then "vec_pop" else s!"v{index}"

/-- Addition chains associate left. A right child addition always needs parentheses. -/
def Expr.render {n : Nat} (layout : Layout) (group : Bool) : Expr n → String
  | .lit value => toString value
  | .var index => layout.name index.val
  | .add lhs rhs =>
    let text := s!"{lhs.render layout layout.groupLeft} + {rhs.render layout true}"
    if group then s!"({text})" else text

def Program.lines {n : Nat} (layout : Layout) : Program n → List String
  | .ret value => [s!"    return {value.render layout false};"]
  | .bind rhs rest =>
    s!"    let {layout.name n}: u8 = {rhs.render layout false};" :: rest.lines layout

def Program.source (program : Program 0) (layout : Layout) : String :=
  let eol := if layout.crlf then "\r\n" else "\n"
  let header := if layout.comment then ["// generated Slice 0 case"] else []
  String.intercalate eol (header ++ ["fn main() -> u8 {"] ++ program.lines layout ++ ["}", ""])

/-- Caps for the random grammar. Every random RHS is either a bounded expression
or a bounded expression plus a read of the preceding local. -/
def maxBindings : Nat := 8
def maxExprDepth : Nat := 3

private def literal (ceiling : Nat) : Gen UInt8 := do
  let boundaries := #[0, 1, 127, 128, 134, 254, 255].filter (· <= ceiling)
  if (← pick 3) == 0 then
    return (boundaries[(← pick boundaries.size)]?.getD 0).toUInt8
  return (← pick (ceiling + 1)).toUInt8

private def randomExpr (scope ceiling : Nat) : Nat → Gen (Expr scope)
  | 0 => do
    let index ← pick (max 1 scope)
    if h : index < scope then
      if (← pick 3) == 0 then return .var ⟨index, h⟩
    return .lit (← literal ceiling)
  | depth + 1 => do
    if (← pick 3) == 0 then randomExpr scope ceiling 0
    else return .add (← randomExpr scope ceiling depth) (← randomExpr scope ceiling depth)

private def randomUsingLatest (scope ceiling : Nat) : Gen (Expr scope) :=
  match scope with
  | 0 => randomExpr 0 ceiling maxExprDepth
  | n + 1 => do
    let expr ← randomExpr (n+1) ceiling maxExprDepth
    let last := Expr.var ⟨n, Nat.lt_succ_self n⟩
    if (← pick 2) == 0 then return .add last expr
    else return .add expr last

private def randomBody (scope ceiling : Nat) : Nat → Gen (Program scope)
  | 0 => return .ret (← randomUsingLatest scope ceiling)
  | count + 1 =>
    return .bind (← randomUsingLatest scope ceiling) (← randomBody (scope+1) ceiling count)

def randomProgram : Gen (Program 0) := do
  let ceiling := if (← pick 2) == 0 then 3 else 255
  randomBody 0 ceiling (← pick (maxBindings + 1))

def randomLayout : Gen Layout := do
  return ⟨(← pick 2) == 0, (← pick 2) == 0, (← pick 2) == 0, (← pick 2) == 0⟩

end Slice0Fuzz
