import Concrete.IntegratedCore
import Concrete.ParserWork
import ConcreteSpec.SealedEquations.Spec.SliceGrammar

/-!
# Elaboration with a charge, and the size of what it returns

`elaborateWork` is the registered Slice 0 elaborator (`IntegratedCore.elaborate slice0`) with a charge
for each tree node its decoder visits; `elaborateWork_result` proves the results equal on every tree, and
`elaborate_eq_run` makes it the code the driver's elaborator compiles to.
Its charge and the size of the surface program it returns are bounded by the weight of the
tree (`decodeSurfaceWork_spec`), and a parse's tree weighs at most the machine's steps and the
payloads of the tokens it read (`derives_weight`, for every slice and every production of the
shared grammar).

One unit is one node or one token of the tree looked at; each decoder function looks at a fixed number of
them before it calls another, and that number is its charge.
-/

namespace Concrete.ElaborationWork
open ConcreteSpec ConcreteSpec.StageInterface ConcreteSpec.StageGrammar
open Concrete.Interfaces
open Concrete.Lex (work_bind_result work_bind_cost work_pure_result work_pure_cost)

/-! ## Sizes -/

/-- The bytes of a name and the bits of a number; the other payloads never reach the surface program. -/
def tokenPayload : TokenValue → Nat
  | .name text => text.utf8ByteSize
  | .integer value .. => value.log2 + 1
  | _ => 0

mutual
  /-- The nodes and leaves of a tree, and the payloads of its leaves. -/
  def treeWeight : SyntaxTree → Nat
    | .node _ fields => 1 + fieldsWeight fields
    | .leaf token => 1 + tokenPayload token.value

  def fieldsWeight : List SyntaxTree → Nat
    | [] => 0
    | tree :: rest => treeWeight tree + fieldsWeight rest
end

/-- The nodes of an expression, the bytes of its names and the bits of its numbers. -/
def exprSize : Surface0.Expr → Nat
  | .integer value .. => 1 + (value.log2 + 1)
  | .local name _ => 1 + name.utf8ByteSize
  | .add left right _ => 1 + exprSize left + exprSize right

def statementSize : Surface0.Statement → Nat
  | .bind binding _ => 1 + binding.name.utf8ByteSize + exprSize binding.rhs
  | .ret value _ => 1 + exprSize value

def bodySize (body : List Surface0.Statement) : Nat := (body.map statementSize).sum

/-! ## The decoder -/

/-- A state of the sum tail's loop: the terms so far and the rest of the tail, which is no larger than the
tail the loop started from (`root`). -/
structure SumTail (root : SyntaxTree) where
  lhs : Surface0.Expr
  tree : SyntaxTree
  inside : sizeOf tree ≤ sizeOf root

private theorem SumTail.product_inside {root : SyntaxTree} {fields : List SyntaxTree} {op rhsProd rest : SyntaxTree}
    (inside : sizeOf (SyntaxTree.node .sumTail (op :: rhsProd :: rest :: fields)) ≤ sizeOf root) :
    sizeOf rhsProd < sizeOf root := by
  simp only [SyntaxTree.node.sizeOf_spec, List.cons.sizeOf_spec] at inside
  omega

private theorem SumTail.rest_inside {root : SyntaxTree} {fields : List SyntaxTree} {op rhsProd rest : SyntaxTree}
    (inside : sizeOf (SyntaxTree.node .sumTail (op :: rhsProd :: rest :: fields)) ≤ sizeOf root) :
    sizeOf rest ≤ sizeOf root := by
  simp only [SyntaxTree.node.sizeOf_spec, List.cons.sizeOf_spec] at inside
  omega

private theorem SumTail.rest_smaller {fields : List SyntaxTree} {op rhsProd rest : SyntaxTree} :
    sizeOf rest < sizeOf (SyntaxTree.node .sumTail (op :: rhsProd :: rest :: fields)) := by
  simp only [SyntaxTree.node.sizeOf_spec, List.cons.sizeOf_spec]
  omega

/-- One node of a sum tail: the product after a `+`, decoded by `product`, which the loop's function gives
for the trees inside `root`. Eight units for the node, and the product's own charge. It matches on the
state's fields, not on `s.tree` with an equation, whose compiled alternatives would be applied to all but
that equation: the front end's audit refuses a partial application of a closure that captures `product`. -/
@[inline] def sumTailStep (root : SyntaxTree)
    (product : (tree : SyntaxTree) → sizeOf tree < sizeOf root → WorkM (Option Surface0.Expr))
    (s : SumTail root) : WorkM (WorkLoop.Next (fun s : SumTail root => sizeOf s.tree) s (Option Surface0.Expr)) :=
  match s with
  | ⟨lhs, .node .sumTail [], _⟩ => do
    WorkM.charge 8
    return .inl (some lhs)
  | ⟨lhs, .node .sumTail [.leaf ⟨opSpan, .fixed .plus _⟩, rhsProd, rest], inside⟩ => do
    WorkM.charge 8
    match ← product rhsProd (SumTail.product_inside inside) with
    | none => return .inl none
    | some rhs =>
      return .inr ⟨⟨.add lhs rhs (toSurfaceSpan opSpan), rest, SumTail.rest_inside inside⟩, SumTail.rest_smaller⟩
  | _ => do
    WorkM.charge 8
    return .inl none

mutual
  def decodeAtomWork : SyntaxTree → WorkM (Option Surface0.Expr)
    | .leaf ⟨span, .integer value .decimal suffix⟩ => do
      WorkM.charge 8
      return some (.integer value suffix (toSurfaceSpan span))
    | .node .construct [.leaf ⟨span, .name name⟩, .node .construct []] => do
      WorkM.charge 8
      return some (.local name (toSurfaceSpan span))
    | .node .group [.leaf ⟨_, .fixed .lparen _⟩, inner, .leaf ⟨_, .fixed .rparen _⟩] => do
      WorkM.charge 8
      decodeExprWork inner
    | _ => do
      WorkM.charge 8
      return none
  termination_by tree => sizeOf tree

  def decodeProductWork : SyntaxTree → WorkM (Option Surface0.Expr)
    | .node .product [atomTree, .node .productTail []] => do
      WorkM.charge 8
      decodeAtomWork atomTree
    | _ => do
      WorkM.charge 8
      return none
  termination_by tree => sizeOf tree

  /-- The terms after the first, left to right: a loop of `WorkLoop.run` over the rest of the tail, whose
  step decodes each product with this function's own call. The step is a closure that gives `sumTailStep`
  all its arguments, so that the front end's audit reads where the decoder goes (`decodeSumTailWork_eq`). -/
  def decodeSumTailWork (lhs : Surface0.Expr) (tail : SyntaxTree) : WorkM (Option Surface0.Expr) :=
    WorkLoop.run _ (fun s => sumTailStep tail (fun tree _ => decodeProductWork tree) s) ⟨lhs, tail, Nat.le_refl _⟩
  termination_by sizeOf tail

  def decodeExprWork : SyntaxTree → WorkM (Option Surface0.Expr)
    | .node .expr [headProd, tail] => do
      WorkM.charge 8
      match ← decodeProductWork headProd with
      | none => return none
      | some head => decodeSumTailWork head tail
    | _ => do
      WorkM.charge 8
      return none
  termination_by tree => sizeOf tree
end

def decodeStatementWork : SyntaxTree → WorkM (Option Surface0.Statement)
  | .node .binding [.leaf ⟨letSpan, .fixed .let_ _⟩,
      .node .letHead [.leaf ⟨nameSpan, .name name⟩,
        .node .letAnnotated [.leaf ⟨_, .fixed .u8 _⟩]],
      rhsTree, .leaf ⟨semiSpan, .fixed .semi _⟩] => do
    WorkM.charge 16
    return (← decodeExprWork rhsTree).map fun rhs => .bind ⟨name, toSurfaceSpan nameSpan, rhs⟩
      (Surface0.statementSpan (toSurfaceSpan letSpan) (toSurfaceSpan semiSpan))
  | .node .return_ [.leaf ⟨retSpan, .fixed .return_ _⟩, valTree, .leaf ⟨semiSpan, .fixed .semi _⟩] => do
    WorkM.charge 16
    return (← decodeExprWork valTree).map fun value =>
      .ret value (Surface0.statementSpan (toSurfaceSpan retSpan) (toSurfaceSpan semiSpan))
  | _ => do
    WorkM.charge 16
    return none

/-- The sealed decoder reads the rest of a body even when a statement does not decode. -/
def decodeBodyWork : SyntaxTree → WorkM (Option (List Surface0.Statement))
  | .node .body [] => do
    WorkM.charge 8
    return some []
  | .node .body [stmtTree, rest] => do
    WorkM.charge 8
    let stmt ← decodeStatementWork stmtTree
    let stmts ← decodeBodyWork rest
    return match stmt, stmts with
      | some stmt, some stmts => some (stmt :: stmts)
      | _, _ => none
  | _ => do
    WorkM.charge 8
    return none

def decodeSurfaceWork : SyntaxTree → WorkM (Option Surface0.Program)
  | .node .program [.node .declList [], .leaf ⟨nameSpan, .name name⟩,
      .leaf ⟨_, .fixed .u8 _⟩, bodyTree, .leaf ⟨closeSpan, .fixed .rbrace _⟩] => do
    WorkM.charge 16
    return (← decodeBodyWork bodyTree).map fun stmts =>
      ⟨name, toSurfaceSpan nameSpan, stmts, toSurfaceSpan closeSpan⟩
  | _ => do
    WorkM.charge 16
    return none

/-- What each decoder owes: the sealed decoder's result, a charge linear in the tree, and a result no
larger than the tree and what it was given. -/
private def Decodes {α : Type} (work : WorkM (Option α)) (result : Option α) (size : α → Nat) (before weight : Nat) :
    Prop :=
  work.result = result ∧ work.cost ≤ 16 * weight ∧ ∀ value, result = some value → size value ≤ before + weight

private theorem Decodes.one {α : Type} {work : WorkM (Option α)} {result : Option α} {size : α → Nat}
    {before weight : Nat} {tree : SyntaxTree} (h : weight = treeWeight tree)
    (same : work.result = result) (cheap : work.cost ≤ 16)
    (small : ∀ value, result = some value → size value ≤ before + weight) : Decodes work result size before weight := by
  have : 1 ≤ treeWeight tree := by cases tree <;> simp only [treeWeight] <;> omega
  exact ⟨same, by omega, small⟩

/-- The sum tail's loop with its step applied to the tail and the product decoder alone, which the proofs
read; the definition gives the step all its arguments in a closure, so that the front end's audit reads
where the decoder goes (`scripts/checks/compiler/ssa_metering.lean`, `auditCharges`). -/
private theorem decodeSumTailWork_eq (lhs : Surface0.Expr) (tail : SyntaxTree) :
    decodeSumTailWork lhs tail =
      WorkLoop.run _ (sumTailStep tail fun tree _ => decodeProductWork tree) ⟨lhs, tail, Nat.le_refl _⟩ := by
  rw [decodeSumTailWork]

private theorem decodeExpr_spec :
    (∀ tree, Decodes (decodeAtomWork tree) (decodeAtom0 tree) exprSize 0 (treeWeight tree)) ∧
    (∀ tree, Decodes (decodeExprWork tree) (decodeExpr0 tree) exprSize 0 (treeWeight tree)) ∧
    (∀ lhs tree, (∀ root inside,
        (WorkLoop.run _ (sumTailStep root fun tree _ => decodeProductWork tree) ⟨lhs, tree, inside⟩).result =
          decodeSumTail0 lhs tree ∧
        (WorkLoop.run _ (sumTailStep root fun tree _ => decodeProductWork tree) ⟨lhs, tree, inside⟩).cost ≤
          16 * treeWeight tree) ∧
      ∀ value, decodeSumTail0 lhs tree = some value → exprSize value ≤ exprSize lhs + treeWeight tree) ∧
    (∀ tree, Decodes (decodeProductWork tree) (decodeProduct0 tree) exprSize 0 (treeWeight tree)) := by
  apply decodeAtom0.mutual_induct
  case case1 =>
    intro span value suffix
    rw [decodeAtomWork]
    refine .one rfl rfl (show 8 ≤ 16 by decide) ?_
    intro _ same
    cases same
    simp only [exprSize, treeWeight, tokenPayload]
    omega
  case case2 =>
    intro span name
    rw [decodeAtomWork]
    refine .one rfl rfl (show 8 ≤ 16 by decide) ?_
    intro _ same
    cases same
    simp only [exprSize, treeWeight, fieldsWeight, tokenPayload]
    omega
  case case3 =>
    intro _ _ inner _ _ ih
    obtain ⟨same, cost, small⟩ := ih
    simp only [decodeAtomWork, decodeAtom0, Decodes, work_bind_result, work_bind_cost, WorkM.charge_cost,
      treeWeight, fieldsWeight, tokenPayload]
    exact ⟨same, by omega, fun value found => by have := small value found; omega⟩
  case case4 =>
    intro tree a b c
    rw [decodeAtomWork, decodeAtom0]
    · exact .one rfl rfl (show 8 ≤ 16 by decide) (fun _ same => nomatch same)
    all_goals assumption
  case case5 =>
    intro head tail refused ih
    obtain ⟨same, cost, _⟩ := ih
    simp only [decodeExprWork, decodeExpr0, Decodes, work_bind_result, work_bind_cost, WorkM.charge_cost,
      treeWeight, fieldsWeight, same, refused]
    exact ⟨rfl, by simp only [work_pure_cost]; omega, fun _ found => nomatch found⟩
  case case6 =>
    intro head tail value found ihHead ihTail
    obtain ⟨same, cost, small⟩ := ihHead
    obtain ⟨work, small'⟩ := ihTail
    obtain ⟨same', cost'⟩ := work tail (Nat.le_refl _)
    have first := small value found
    simp only [decodeExprWork, decodeExpr0, decodeSumTailWork_eq, Decodes, work_bind_result, work_bind_cost,
      WorkM.charge_cost, treeWeight, fieldsWeight, same, found]
    exact ⟨same', by omega, fun result last => by have := small' result last; omega⟩
  case case7 =>
    intro tree a
    rw [decodeExprWork, decodeExpr0]
    · exact .one rfl rfl (show 8 ≤ 16 by decide) (fun _ same => nomatch same)
    all_goals assumption
  case case8 =>
    intro lhs
    refine ⟨fun root inside => ?_, ?_⟩
    · obtain ⟨same, cost⟩ := WorkLoop.run_step _ (sumTailStep root fun tree _ => decodeProductWork tree)
        ⟨lhs, .node .sumTail [], inside⟩
      exact ⟨same, by rw [cost]; simp only [treeWeight, fieldsWeight]; exact (show 8 + 0 + 0 ≤ 16 * (1 + 0) by decide)⟩
    · intro _ same
      cases same
      exact Nat.le_add_right _ _
  case case9 =>
    intro lhs _ _ rhs rest refused ih
    obtain ⟨same, cost, _⟩ := ih
    simp only [decodeSumTail0, refused, treeWeight, fieldsWeight, tokenPayload]
    refine ⟨fun root inside => ?_, fun _ found => nomatch found⟩
    obtain ⟨same', cost'⟩ := WorkLoop.run_step _ (sumTailStep root fun tree _ => decodeProductWork tree)
      ⟨lhs, .node .sumTail [.leaf ⟨_, .fixed .plus _⟩, rhs, rest], inside⟩
    simp only [sumTailStep, work_bind_result, work_bind_cost, WorkM.charge_cost, same, refused,
      work_pure_result, work_pure_cost] at same' cost'
    exact ⟨same', by omega⟩
  case case10 =>
    intro lhs _ _ rhs rest value found ihHead ihTail
    obtain ⟨same, cost, small⟩ := ihHead
    obtain ⟨work, small'⟩ := ihTail
    have first := small value found
    simp only [decodeSumTail0, found, treeWeight, fieldsWeight, tokenPayload]
    refine ⟨fun root inside => ?_, fun result last => ?_⟩
    · obtain ⟨same', cost'⟩ := WorkLoop.run_step _ (sumTailStep root fun tree _ => decodeProductWork tree)
        ⟨lhs, .node .sumTail [.leaf ⟨_, .fixed .plus _⟩, rhs, rest], inside⟩
      simp only [sumTailStep, work_bind_result, work_bind_cost, WorkM.charge_cost, same, found,
        work_pure_result, work_pure_cost] at same' cost'
      obtain ⟨same'', cost''⟩ := work root (SumTail.rest_inside inside)
      exact ⟨same'.trans same'', by omega⟩
    · have := small' result last
      simp only [exprSize] at this
      omega
  case case11 =>
    intro tree lhs a b
    have refused : decodeSumTail0 lhs tree = none := by
      rw [decodeSumTail0] <;> assumption
    have some' : 1 ≤ treeWeight tree := by cases tree <;> simp only [treeWeight] <;> omega
    rw [refused]
    refine ⟨fun root inside => ?_, fun _ same => nomatch same⟩
    have stops : ∀ s : SumTail root, s.tree = tree →
        sumTailStep root (fun tree _ => decodeProductWork tree) s = (do WorkM.charge 8; return .inl none) := by
      intro s shape
      unfold sumTailStep
      split
      · exact absurd shape.symm (by assumption)
      · exact absurd shape.symm (by apply_assumption)
      · rfl
    obtain ⟨same', cost'⟩ := WorkLoop.run_step _ (sumTailStep root fun tree _ => decodeProductWork tree)
      ⟨lhs, tree, inside⟩
    rw [stops _ rfl] at same' cost'
    exact ⟨same', by rw [cost']; exact Nat.le_trans (show 8 + 0 + 0 ≤ 16 by decide) (by omega)⟩
  case case12 =>
    intro inner ih
    obtain ⟨same, cost, small⟩ := ih
    simp only [decodeProductWork, decodeProduct0, Decodes, work_bind_result, work_bind_cost, WorkM.charge_cost,
      treeWeight, fieldsWeight]
    exact ⟨same, by omega, fun value found => by have := small value found; omega⟩
  case case13 =>
    intro tree a
    rw [decodeProductWork, decodeProduct0]
    · exact .one rfl rfl (show 8 ≤ 16 by decide) (fun _ same => nomatch same)
    all_goals assumption

private theorem decodeStatement_spec (tree : SyntaxTree) :
    Decodes (decodeStatementWork tree) (decodeStatement0 tree) statementSize 0 (treeWeight tree) := by
  have expr := decodeExpr_spec.2.1
  unfold decodeStatementWork
  split
  · rename_i rhs _ _
    obtain ⟨same, cost, small⟩ := expr rhs
    simp only [decodeStatement0, Decodes, work_bind_result, work_bind_cost, WorkM.charge_cost, work_pure_result, work_pure_cost,
      treeWeight, fieldsWeight, tokenPayload, same]
    refine ⟨by cases decodeExpr0 rhs <;> rfl, by omega, ?_⟩
    intro value found
    cases decoded : decodeExpr0 rhs with
    | none => rw [decoded] at found; cases found
    | some e =>
      rw [decoded] at found
      cases found
      have := small e decoded
      simp only [statementSize]
      omega
  · rename_i rhs _ _
    obtain ⟨same, cost, small⟩ := expr rhs
    simp only [decodeStatement0, Decodes, work_bind_result, work_bind_cost, WorkM.charge_cost, work_pure_result, work_pure_cost,
      treeWeight, fieldsWeight, tokenPayload, same]
    refine ⟨by cases decodeExpr0 rhs <;> rfl, by omega, ?_⟩
    intro value found
    cases decoded : decodeExpr0 rhs with
    | none => rw [decoded] at found; cases found
    | some e =>
      rw [decoded] at found
      cases found
      have := small e decoded
      simp only [statementSize]
      omega
  · rw [decodeStatement0]
    · exact .one rfl rfl (show 16 ≤ 16 by decide) (fun _ same => nomatch same)
    all_goals assumption

private theorem decodeBody_spec (tree : SyntaxTree) :
    Decodes (decodeBodyWork tree) (decodeBody0 tree) bodySize 0 (treeWeight tree) := by
  induction tree using decodeBody0.induct with
  | case1 =>
    refine .one rfl rfl (show 8 ≤ 16 by decide) ?_
    intro _ same
    cases same
    exact Nat.zero_le _
  | case2 stmt rest value values found' found ih =>
    obtain ⟨same, cost, small⟩ := decodeStatement_spec stmt
    obtain ⟨same', cost', small'⟩ := ih
    have := small value found
    have := small' values found'
    simp only [decodeBodyWork, decodeBody0, Decodes, work_bind_result, work_bind_cost, WorkM.charge_cost,
      treeWeight, fieldsWeight, same, same', found, found', work_pure_cost]
    refine ⟨rfl, by omega, ?_⟩
    intro _ last
    cases last
    simp only [bodySize, List.map_cons, List.sum_cons] at *
    omega
  | case3 stmt rest refused ih =>
    obtain ⟨same, cost, small⟩ := decodeStatement_spec stmt
    obtain ⟨same', cost', small'⟩ := ih
    simp only [decodeBodyWork, decodeBody0, Decodes, work_bind_result, work_bind_cost, WorkM.charge_cost,
      treeWeight, fieldsWeight, same, same', work_pure_cost]
    refine ⟨rfl, by omega, ?_⟩
    intro result last
    cases last
  | case4 tree a b =>
    rw [decodeBodyWork, decodeBody0]
    · exact .one rfl rfl (show 8 ≤ 16 by decide) (fun _ same => nomatch same)
    all_goals assumption

/-- **The elaborator's decoder**: the sealed decoder's result, a charge of at most sixteen units for each
unit of the tree's weight, and a program whose body is no larger than the tree. -/
theorem decodeSurfaceWork_spec (tree : SyntaxTree) :
    (decodeSurfaceWork tree).result = Elab.surfaceProgram tree ∧
      (decodeSurfaceWork tree).cost ≤ 16 * treeWeight tree ∧
      ∀ program, Elab.surfaceProgram tree = some program → bodySize program.body ≤ treeWeight tree := by
  unfold Elab.surfaceProgram
  have whole : Decodes (decodeSurfaceWork tree) (decodeSurface0 tree) (fun program => bodySize program.body) 0
      (treeWeight tree) := by
    unfold decodeSurfaceWork
    split
    · rename_i body _ _
      obtain ⟨same, cost, small⟩ := decodeBody_spec body
      simp only [decodeSurface0, Decodes, work_bind_result, work_bind_cost, WorkM.charge_cost, work_pure_result, work_pure_cost,
        treeWeight, fieldsWeight, tokenPayload, same]
      refine ⟨by cases decodeBody0 body <;> rfl, by omega, ?_⟩
      intro value found
      cases decoded : decodeBody0 body with
      | none => rw [decoded] at found; cases found
      | some rows =>
        rw [decoded] at found
        cases found
        have := small rows decoded
        simp only
        omega
    · rw [decodeSurface0]
      · exact .one rfl rfl (show 16 ≤ 16 by decide) (fun _ same => nomatch same)
      all_goals assumption
  simpa only [Decodes, Nat.zero_add] using whole

/-! ## The stage -/

/-- The registered Slice 0 elaborator with its charge. -/
def elaborateWork (ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) :
    WorkM (Except ElabRefusal (AdmissionInput (sliceLanguage slice0))) := do
  WorkM.charge 3
  if ast.source.slice = slice0 then
    match ast with
    | ⟨source, .inl tree⟩ =>
      match ← decodeSurfaceWork tree with
      | some program => return .ok (.pending source.project (.zero program) rfl)
      | none => return .error (.invalidTree source.entryFile)
    | ⟨_, .inr never⟩ => nomatch never
  else return .error (.sliceMismatch slice0 ast.source.slice)

/-- The weight of the tree a parse returned. -/
def astWeight (ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) : Nat :=
  match ast with
  | ⟨_, .inl tree⟩ => treeWeight tree
  | ⟨_, .inr never⟩ => nomatch never

/-- Forgetting the charge gives the registered elaborator's result on every tree. -/
@[simp] theorem elaborateWork_result (ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) :
    (elaborateWork ast).result = IntegratedCore.elaborate slice0 ast := by
  obtain ⟨source, tree⟩ := ast
  by_cases here : source.slice = slice0
  · cases tree with
    | inr never => exact nomatch never
    | inl tree =>
      rw [IntegratedCore.elaborate_slice0_inl source tree here]
      simp only [elaborateWork, work_bind_result, here, ↓reduceIte, (decodeSurfaceWork_spec tree).1]
      cases Elab.surfaceProgram tree <;> rfl
  · simp only [elaborateWork, work_bind_result, here, ↓reduceIte, IntegratedCore.elaborate]
    rfl

/-- The registered Slice 0 elaborator, as the pass bundle the driver runs names it. -/
def elaborate (ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) :
    Except ElabRefusal (AdmissionInput (sliceLanguage slice0)) := IntegratedCore.elaborate slice0 ast

theorem elaborateWork_cost (ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) :
    (elaborateWork ast).cost ≤ 16 * astWeight ast + 3 := by
  obtain ⟨source, tree⟩ := ast
  simp only [elaborateWork, work_bind_cost, WorkM.charge_cost]
  split
  · cases tree with
    | inr never => exact nomatch never
    | inl tree =>
      have cost := (decodeSurfaceWork_spec tree).2.1
      simp only [work_bind_cost, astWeight]
      split <;> simp only [work_pure_cost] <;> omega
  · simp only [work_pure_cost]
    omega

/-- The charged decoder, the elaborator it computes and its bound. -/
def elaborateBounded : BoundedWork elaborate fun ast => 16 * astWeight ast + 3 :=
  ⟨elaborateWork, elaborateWork_result, elaborateWork_cost⟩

/-- The code of `elaborate` (`elaborate_eq_run`). -/
def elaborateRun (ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) :
    Except ElabRefusal (AdmissionInput (sliceLanguage slice0)) := elaborateBounded.run ast

/-- The compiler runs the bounded charged decoder for the registered elaborator, wherever this module is
imported. -/
@[csimp] theorem elaborate_eq_run : @elaborate = @elaborateRun := elaborateBounded.run_eq.symm

/-- What elaboration returns is a surface program no larger than the tree. -/
theorem elaborate_size {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)}
    {pending : AdmissionInput (sliceLanguage slice0)} (ran : IntegratedCore.elaborate slice0 ast = .ok pending) :
    ∃ program, pending = .pending ast.source.project (.zero program) rfl ∧ bodySize program.body ≤ astWeight ast := by
  obtain ⟨source, tree⟩ := ast
  by_cases here : source.slice = slice0
  · cases tree with
    | inr never => exact nomatch never
    | inl tree =>
      rw [IntegratedCore.elaborate_slice0_inl source tree here] at ran
      cases decoded : Elab.surfaceProgram tree with
      | none => rw [decoded] at ran; cases ran
      | some program =>
        rw [decoded] at ran
        cases ran
        exact ⟨program, rfl, (decodeSurfaceWork_spec tree).2.2 program decoded⟩
  · simp only [IntegratedCore.elaborate, here, ↓reduceIte] at ran
    cases ran

/-! ## The weight of a parse -/

/-- The weight of a value of the shared grammar. -/
def valueWeight : (n : Fin GrammarData.Nonterminal.count) → earlyValue n → Nat
  | ⟨0, _⟩, value => match (show SyntaxTree ⊕ Empty from value) with
    | .inl tree => treeWeight tree
    | .inr never => nomatch never
  | ⟨_ + 1, _⟩, value => treeWeight (show SyntaxTree from value)

/-- The weights of a production's arguments. -/
def argsWeight : (rhs : List (Concrete.LL1.Sym Surface0.Terminal (Fin GrammarData.Nonterminal.count))) →
    ActionArgs earlyValue rhs → Nat
  | [], _ => 0
  | .t _ :: rest, args => tokenPayload args.1.value + argsWeight rest args.2
  | .n n :: rest, args => valueWeight n args.1 + argsWeight rest args.2

/-- An action builds a tree no heavier than the constructors it counts and the part `w` of its input. -/
private def Builds {In : Type} (input : In) (action : Action In SyntaxTree) (w : Nat) : Prop :=
  treeWeight (action.eval input).2 ≤ (action.eval input).1 + w

private def BuildsAll {In : Type} (input : In) (fields : List (Action In SyntaxTree)) (w : Nat) : Prop :=
  let built := Action.eval input (fields.foldr Action.cons (.constant []))
  fieldsWeight built.2 ≤ built.1 + w

private theorem Builds.leaf {In : Type} (input : In) (token : Action In SurfaceToken) :
    Builds input (.leaf token) (tokenPayload (token.eval input).2.value) := by
  simp only [Builds, Action.eval, treeWeight]
  omega

private theorem Builds.child {In : Type} (input : In) (tree : Action In SyntaxTree) :
    Builds input tree (treeWeight (tree.eval input).2) := Nat.le_add_left _ _

/-- The sealed grammar's node constructor is private, so it is named here by what it is. -/
private theorem Builds.node {In : Type} {input : In}
    {make : SurfaceNode → List (Action In SyntaxTree) → Action In SyntaxTree} {tag : SurfaceNode}
    {fields : List (Action In SyntaxTree)} {w : Nat} (all : BuildsAll input fields w)
    (made : make = fun tag fields => .node tag (fields.foldr Action.cons (.constant []))) :
    Builds input (make tag fields) w := by
  subst made
  simp only [Builds, BuildsAll, Action.eval, treeWeight] at *
  omega

private theorem BuildsAll.nil {In : Type} (input : In) : BuildsAll input ([] : List (Action In SyntaxTree)) 0 :=
  Nat.zero_le _

private theorem BuildsAll.cons {In : Type} {input : In} {first : Action In SyntaxTree}
    {rest : List (Action In SyntaxTree)} {w w' : Nat} (head : Builds input first w) (tail : BuildsAll input rest w') :
    BuildsAll input (first :: rest) (w + w') := by
  simp only [Builds, BuildsAll, List.foldr_cons, Action.eval, fieldsWeight] at *
  omega

private theorem Builds.within {In : Type} {input : In} {action : Action In SyntaxTree} {total : Nat}
    (built : ∃ w, Builds input action w ∧ w ≤ total) :
    treeWeight (action.eval input).2 ≤ (action.eval input).1 + total := by
  obtain ⟨w, built, fits⟩ := built
  unfold Builds at built
  omega

private theorem Builds.start {In : Type} {input : In} {action : Action In SyntaxTree} {total : Nat}
    (built : ∃ w, Builds input action w ∧ w ≤ total) :
    valueWeight (earlyNt .program) (Action.eval input (.inl action : Action In (SyntaxTree ⊕ Empty))).2 ≤
      (Action.eval input (.inl action : Action In (SyntaxTree ⊕ Empty))).1 + total := by
  have within := Builds.within built
  change treeWeight (action.eval input).2 ≤ (action.eval input).1 + 1 + total
  omega

-- Unification below matches these by name; unfolding them at each failed alternative is most of the cost.
attribute [local irreducible] Builds BuildsAll treeWeight tokenPayload in
/-- No production's action builds more than it counts and what it was given. -/
theorem action_weight (id : GrammarData.ProductionId) (args : ActionArgs earlyValue (earlyRhs id)) :
    valueWeight _ ((earlyAction id).eval args).2 ≤
      ((earlyAction id).eval args).1 + argsWeight (earlyRhs id) args := by
  revert args
  cases id
  all_goals
    dsimp only [earlyAction, GrammarData.ProductionId.row, earlyRhs, List.map, argsWeight, List.foldr, ActionArgs]
    intro args
  all_goals
    first
      | apply Builds.start
      | apply Builds.within (action := _)
    apply Exists.intro
    constructor
    -- Build the tree, which finds its weight: the parts of the production that carry one.
    · repeat first
        | exact BuildsAll.nil _
        | apply BuildsAll.cons
        | exact Builds.leaf _ _
        | apply Builds.node (made := rfl)
        | exact Builds.child _ _
    -- Those parts are among the production's arguments, in the same order.
    · try simp only [Nat.add_assoc]
      repeat first
        | exact Nat.le_refl _
        | exact Nat.zero_le _
        | exact Nat.le_add_right _ _
        | refine Nat.le_trans (Nat.le_of_eq (Nat.zero_add _)) ?_
        | refine Nat.add_le_add (Nat.le_refl _) ?_
        | refine Nat.le_trans ?_ (Nat.le_add_left _ _)

/-- A derivation's tree weighs at most its steps and the payloads of its tokens, at every slice. -/
theorem derives_weight {slice : Slice} {n : Fin GrammarData.Nonterminal.count} {tokens : List SurfaceToken}
    {value : earlyValue n} {steps : Nat} (h : Derives earlySharedGrammar slice n tokens value steps) :
    valueWeight n value ≤ steps + (tokens.map fun token => tokenPayload token.value).sum := by
  refine Derives.rec (g := earlySharedGrammar) (slice := slice)
    (motive_1 := fun n tokens value steps _ =>
      valueWeight n value ≤ steps + (tokens.map fun token => tokenPayload token.value).sum)
    (motive_2 := fun rhs tokens args steps _ =>
      argsWeight rhs args ≤ steps + (tokens.map fun token => tokenPayload token.value).sum)
    ?_ (Nat.le_refl 0) ?_ ?_ h
  · intro production tokens args steps member _ _ ih
    obtain ⟨id, _, rfl⟩ := List.mem_map.mp (show production ∈ GrammarData.productionIds.map earlyProduction from member)
    have built := action_weight id args
    have order (a b c : Nat) : a + (b + c) ≤ b + 1 + a + c := by omega
    exact Nat.le_trans built (Nat.le_trans (Nat.add_le_add_left ih _) (order _ _ _))
  · intro _ token rhs tokens args steps _ _ _ ih
    simp only [argsWeight, List.map_cons, List.sum_cons]
    omega
  · intro n rhs head tail value args left right _ _ ih ih'
    simp only [argsWeight, List.map_append, List.sum_append]
    omega

/-- **The tree of an accepted parse** weighs at most the machine's steps and the payloads of the
tokens. -/
theorem parsed_weight {stream : TokenStream} {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)}
    (parsed : (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream = .ok ast) :
    astWeight ast ≤ ((sliceParser slice0).run stream.parserView).1 +
      (stream.parserView.tokens.toList.map fun token => tokenPayload token.value).sum := by
  obtain ⟨_, steps, derivation, _, few, _⟩ :=
    parserEngine_ok_sound (sliceParser slice0) stream.parserView ast ((parserEntry_run_eq_ok_iff _ _ _ _).mp parsed)
  have weight := derives_weight derivation
  obtain ⟨source, tree⟩ := ast
  cases tree with
  | inr never => exact nomatch never
  | inl tree =>
    exact Nat.le_trans weight (Nat.add_le_add_right few _)

end Concrete.ElaborationWork
