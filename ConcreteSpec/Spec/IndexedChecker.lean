import ConcreteSpec.Spec.Slice1Context
import ConcreteSpec.Spec.Slice1Checker

namespace ConcreteSpec
open Core (AList)
open Admission (AtomTypeFailure Reason Refusal Discharge Locus Fault)

namespace IndexedContext

def inferAtomType (Γ : IndexedContext) : Atom → Except AtomTypeFailure Ty
  | .int t n => if t.inRange n then .ok (.scalar (.int t)) else .error (.outOfRange t n)
  | .bool _ => .ok (.scalar .bool)
  | .copy x | .move x => match (Γ.lookup x).map Entry.ty with
    | some ty => .ok ty
    | none => .error (.unbound x)

def inferAddOperand (Γ : IndexedContext) (a : Atom) : Except Reason IntTy :=
  match inferAtomType Γ a with
  | .ok (.scalar (.int t)) => .ok t
  | .ok actual => .error (.additionOperandType a (.wrongType actual))
  | .error cause => .error (.additionOperandType a (.atomFailure cause))

/-- Check field initializers in written order; a field's initializer is the operand at its
slot (`Expr.atoms` of a constructor). -/
def checkFieldTypes (Γ : IndexedContext) (d : StructDecl) (slot : Nat) : List (Name × Atom) → Except Fault Unit
  | [] => .ok ()
  | (field, atom) :: rest => do
    let some expected := AList.lookup d.fields field | .error (.operand slot, .unknownStructField d.name field)
    let actual ← (inferAtomType Γ atom).mapError (fun cause =>
      (.operand slot, .structFieldType d.name field atom expected (.atomFailure cause)))
    if actual = .scalar expected then checkFieldTypes Γ d (slot + 1) rest
    else .error (.operand slot, .structFieldType d.name field atom expected (.wrongType actual))

/-- The executable form of `FieldsTy`, with the rejected initializer or shape rule. -/
def checkFields (Γ : IndexedContext) (d : StructDecl) (fs : List (Name × Atom)) : Except Fault Unit := do
  rejectFound (firstRepeated? (fs.map Prod.fst)) (fun f => (.operation, .duplicateStructInitializer d.name f))
  checkFieldTypes Γ d 0 fs
  rejectFound (d.fields.find? (fun q => (AList.lookup fs q.1).isNone))
    (fun q => (.operation, .missingStructField d.name q.1))

/-- The occurrence an expression's type is reported at: an atom's operand, or the operation. -/

def inferExprType (Δ : Decls) (Γ : IndexedContext) : Expr → Except Fault Ty
  | .atom a => (inferAtomType Γ a).mapError fun
    | .unbound x => (.operand 0, .unknownBinding x)
    | .outOfRange t n => (.operand 0, .literalOutOfRange t n)
  | .add l r => do
    let lt ← (inferAddOperand Γ l).mapError ((.operand 0, ·))
    let rt ← (inferAddOperand Γ r).mapError ((.operand 1, ·))
    if lt = rt then .ok (.scalar (.int lt)) else .error (.operation, .additionTypeMismatch l r lt rt)
  | .mk s fs => do
    let some d := findDecl Δ s | .error (.constructorName, .unknownStruct s)
    checkFields Γ d fs
    .ok (.struct s)

def requireExprType (Δ : Decls) (Γ : IndexedContext) (expected : Ty) (e : Expr) : Except Fault Unit := do
  let actual ← inferExprType Δ Γ e
  if actual = expected then .ok () else .error (e.resultLocus, .expressionType expected actual)



def useAtom (Δ : Decls) (Γ : IndexedContext) : Atom → Except Reason IndexedContext
  | .int _ _ | .bool _ => .ok Γ
  | .copy x => match Γ.lookup x with
    | some e =>
      if e.live then
        if e.ty.isCopy Δ then .ok (Γ.mark x false e) else .error (.copyOfLinear x)
      else .error (.movedBinding x)
    | none => .error (.unknownBinding x)
  | .move x => match Γ.lookup x with
    | some e =>
      if e.live then
        if e.ty.isCopy Δ then .error (.moveOfCopy x) else .ok (Γ.mark x true e)
      else .error (.movedBinding x)
    | none => .error (.unknownBinding x)

def knownAtom (Γ : IndexedContext) : Atom → Option Scalar
  | .int t n => some (.int t n)
  | .bool b => some (.bool b)
  | .copy x => (Γ.lookup x).bind Entry.known
  | .move _ => none

def knownExpr (Γ : IndexedContext) : Expr → Option Scalar
  | .atom a => knownAtom Γ a
  | .add l r => match knownAtom Γ l, knownAtom Γ r with
    | some (.int t a), some (.int t' b) =>
      if t = t' ∧ t.inRange (a + b) = true then some (.int t (a + b)) else none
    | _, _ => none
  | .mk _ _ => none

def knownFieldsAtom (Γ : IndexedContext) : Atom → List (Name × Option Scalar)
  | .int _ _ => []
  | .bool _ => []
  | .copy x => match Γ.lookup x with
    | some e => e.kfields
    | none => []
  | .move x => match Γ.lookup x with
    | some e => e.kfields
    | none => []

def knownFields (Γ : IndexedContext) : Expr → List (Name × Option Scalar)
  | .atom a => knownFieldsAtom Γ a
  | .add _ _ => []
  | .mk _ fs => AList.map (knownAtom Γ) fs

def atomBounds (Γ : IndexedContext) : Atom → Option (IntTy × Int × Int)
  | .int t n => some (t, n, n)
  | .bool _ => none
  | .copy x => match Γ.lookup x with
    | some e => match e.ty, e.known with
      | .scalar (.int t), some (.int _ n) => some (t, n, n)
      | .scalar (.int t), _ => some (t, t.min, t.max)
      | _, _ => none
    | none => none
  | .move _ => none

def admitted (Γ : IndexedContext) : Expr → Bool
  | .add l r => match atomBounds Γ l, atomBounds Γ r with
    | some (t, a, b), some (t', c, d) => decide (t = t' ∧ t.min ≤ a + c ∧ b + d ≤ t.max)
    | _, _ => false
  | _ => true

def bindPat (d : StructDecl) (K : List (Name × Option Scalar)) : List (Name × Binder) → IndexedContext → IndexedContext
  | [], Γ => Γ
  | (_, .wild) :: rest, Γ => bindPat d K rest Γ
  | (f, .name x) :: rest, Γ =>
    match AList.lookup d.fields f with
    | some st => bindPat d K rest
        (Γ.bind x { ty := .scalar st, live := true, used := false, known := fieldFact K f })
    | none => bindPat d K rest Γ

def checkPatternBinders (Γ : IndexedContext) (pat : List (Name × Binder)) : Except Reason Unit := do
  let names := patNames pat
  rejectFound (firstRepeated? names) .repeatedPatternBinder
  rejectFound (names.find? (fun x => (Γ.lookup x).isSome)) .patternBinderAlreadyBound

/-- Read atoms in evaluation order and report the exact rejected read at its slot. -/
def readAtoms (Δ : Decls) (Γ : IndexedContext) (slot : Nat) : List Atom → Except Fault IndexedContext
  | [] => .ok Γ
  | a :: as => match useAtom Δ Γ a with
    | .ok Γ₁ => readAtoms Δ Γ₁ (slot + 1) as
    | .error reason => .error (.operand slot, reason)

def permits (policy : ArithmeticPolicy) (Γ : IndexedContext) (e : Expr) : Bool :=
  match policy with
  | .static => admitted Γ e
  | .runtime => true

/-- Check typing and reads before testing arithmetic evidence in the pre-read context. -/
def checkStmtExprWith (policy : ArithmeticPolicy) (Δ : Decls) (Γ : IndexedContext) (t : Ty) (e : Expr) : Except Fault IndexedContext := do
  requireExprType Δ Γ t e
  let next ← readAtoms Δ Γ 0 e.atoms
  if permits policy Γ e then .ok next
  else .error (.operation, .additionOverflowUnproven)



/-- Check one statement, retaining its output context for the next statement. A binder's
freshness, a wildcard's disposal and a destructure's struct and pattern are reported at the
binder; the expression's obligations at the occurrence each names. -/
def checkStmtWith (policy : ArithmeticPolicy) (Δ : Decls) (Γ : IndexedContext) : Stmt → Except Fault IndexedContext
  | .let_ (.name x) t e => do
    if (Γ.lookup x).isNone then
      let next ← checkStmtExprWith policy Δ Γ t e
      .ok (next.bind x { ty := t, live := true, used := false,
                         known := knownExpr Γ e, kfields := knownFields Γ e })
    else .error (.binder, .duplicateBinding x)
  | .let_ .wild t e => do
    let next ← checkStmtExprWith policy Δ Γ t e
    if t.isCopy Δ then .ok next else .error (.binder, .discardLinear t)
  | .letStruct s pat e => do
    let next ← checkStmtExprWith policy Δ Γ (.struct s) e
    let some d := findDecl Δ s | .error (.binder, .unknownStruct s)
    (checkPattern d pat).mapError ((.binder, ·))
    (checkPatternBinders next pat).mapError ((.binder, ·))
    .ok (bindPat d (knownFields Γ e) pat next)

def checkEnd (Δ : Decls) (Γ : IndexedContext) : Terminator → Except Fault Unit
  | .abort _ => (finishChecks Δ false Γ.snapshot).mapError ((.operation, ·))
  | .ret r => do
    requireExprType Δ Γ (.scalar (.int .u8)) (.atom r)
    let next ← (useAtom Δ Γ r).mapError ((.operand 0, ·))
    (finishChecks Δ true next.snapshot).mapError ((.operation, ·))

def issueDischarge (ctx : IndexedContext) (position : Nat) :
    ArithmeticPolicy → Stmt → List Discharge
  | .runtime, _ => []
  | .static, .let_ _ (.scalar (.int ty)) (.add left right) =>
    [⟨position, ty, left, right, ctx.snapshot⟩]
  | .static, _ => []

def checkCoreBodyWith (policy : ArithmeticPolicy) (Δ : Decls) (Γ : IndexedContext) (position : Nat) :
    List Stmt → Terminator → Except Refusal (List Discharge)
  | [], ending => match checkEnd Δ Γ ending with
    | .ok () => .ok []
    | .error (locus, reason) => .error (.atPosition position locus reason)
  | s :: ss, ending => match checkStmtWith policy Δ Γ s with
    | .error (locus, reason) => .error (.atPosition position locus reason)
    | .ok Γ₁ => match checkCoreBodyWith policy Δ Γ₁ (position + 1) ss ending with
      | .error refusal => .error refusal
      | .ok tail => .ok (issueDischarge Γ position policy s ++ tail)

end IndexedContext

/-- Admission through the indexed Core context. -/
def checkProgramIndexed (policy : ArithmeticPolicy) (p : Program) : Except Refusal (List Discharge) :=
  match checkDecls p.decls with
  | .ok () => IndexedContext.checkCoreBodyWith policy p.decls .empty 0 p.body p.ending
  | .error reason => .error reason

end ConcreteSpec

-- Realize the executable equations in their defining module.
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.admitted.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.atomBounds.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.bindPat.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.checkCoreBodyWith.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.checkEnd.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.checkFieldTypes.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.checkFields.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.checkPatternBinders.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.checkStmtExprWith.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.checkStmtWith.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.inferAddOperand.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.inferAtomType.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.inferExprType.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.knownAtom.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.knownExpr.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.knownExpr._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.knownFields.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.knownFieldsAtom.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.permits.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.readAtoms.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.requireExprType.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.useAtom.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkProgramIndexed.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.inferAddOperand._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.IndexedContext.inferAddOperand._sparseCasesOn_2.else_eq
