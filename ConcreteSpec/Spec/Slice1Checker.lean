import ConcreteSpec.Spec.NameTrie
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1Refusal
import ConcreteSpec.Admission.Types

/-!
# The executable slice-1 checker

PROPOSED: not normative until the owner freezes Core (ROADMAP A2c). Part of `ConcreteSpec.Spec`;
see `ConcreteSpec/README.md`.
-/

namespace ConcreteSpec
open Core (AList)
open Admission (AtomTypeFailure Reason Refusal Discharge Locus Fault)

/-! ### The checker

`check` is an executable checker. It is not the specification: the judgments above are.
`check_iff` (`Proofs/Checker.lean`) proves the two agree, which is what lets the examples below be
decided by running `check`. -/

instance (Γ : Ctx) (x : Var) : Decidable (Fresh Γ x) := by
  unfold Fresh; infer_instance

instance (Δ : Decls) (Γ : Ctx) : Decidable (Discharged Δ Γ) := by
  unfold Discharged; infer_instance

instance (Δ : Decls) : Decidable (DeclsOk Δ) := by
  unfold DeclsOk; infer_instance

/-- Visit declarations and fields in order, stopping at the first repeat. -/
def firstRepeated? {α : Type} [DecidableEq α] (xs : List α) (seen : List α := []) : Option α :=
  match xs with
  | [] => none
  | x :: rest => if x ∈ seen then some x else firstRepeated? rest (x :: seen)

/-- Convert a detected violation to a refusal with the offending item. -/
def rejectFound {α ε : Type} (found : Option α) (reason : α → ε) : Except ε Unit :=
  match found with
  | none => .ok ()
  | some item => .error (reason item)

/-- Infer an atom's type without erasing the reason it could not be typed. -/
def inferAtomType (Γ : TyCtx) : Atom → Except AtomTypeFailure Ty
  | .int t n => if t.inRange n then .ok (.scalar (.int t)) else .error (.outOfRange t n)
  | .bool _ => .ok (.scalar .bool)
  | .copy x | .move x => match AList.lookup Γ x with
    | some ty => .ok ty
    | none => .error (.unbound x)

def inferAddOperand (Γ : TyCtx) (a : Atom) : Except Reason IntTy :=
  match inferAtomType Γ a with
  | .ok (.scalar (.int t)) => .ok t
  | .ok actual => .error (.additionOperandType a (.wrongType actual))
  | .error cause => .error (.additionOperandType a (.atomFailure cause))

/-- Check field initializers in written order; a field's initializer is the operand at its
slot (`Expr.atoms` of a constructor). -/
def checkFieldTypes (Γ : TyCtx) (d : StructDecl) (slot : Nat) : List (Name × Atom) → Except Fault Unit
  | [] => .ok ()
  | (field, atom) :: rest => do
    let some expected := AList.lookup d.fields field | .error (.operand slot, .unknownStructField d.name field)
    let actual ← (inferAtomType Γ atom).mapError (fun cause =>
      (.operand slot, .structFieldType d.name field atom expected (.atomFailure cause)))
    if actual = .scalar expected then checkFieldTypes Γ d (slot + 1) rest
    else .error (.operand slot, .structFieldType d.name field atom expected (.wrongType actual))

/-- The executable form of `FieldsTy`, with the rejected initializer or shape rule. -/
def checkFields (Γ : TyCtx) (d : StructDecl) (fs : List (Name × Atom)) : Except Fault Unit := do
  rejectFound (firstRepeated? (fs.map Prod.fst)) (fun f => (.operation, .duplicateStructInitializer d.name f))
  checkFieldTypes Γ d 0 fs
  rejectFound (d.fields.find? (fun q => (AList.lookup fs q.1).isNone))
    (fun q => (.operation, .missingStructField d.name q.1))

/-- The occurrence an expression's type is reported at: an atom's operand, or the operation. -/
def Expr.resultLocus : Expr → Locus
  | .atom _ => .operand 0
  | _ => .operation

def inferExprType (Δ : Decls) (Γ : TyCtx) : Expr → Except Fault Ty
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

def requireExprType (Δ : Decls) (Γ : TyCtx) (expected : Ty) (e : Expr) : Except Fault Unit := do
  let actual ← inferExprType Δ Γ e
  if actual = expected then .ok () else .error (e.resultLocus, .expressionType expected actual)

/-- Read an atom, distinguishing name, lifetime and read-mode violations. -/
def useAtom (Δ : Decls) (Γ : Ctx) : Atom → Except Reason Ctx
  | .int _ _ | .bool _ => .ok Γ
  | .copy x => match AList.lookup Γ x with
    | some e =>
      if e.live then
        if e.ty.isCopy Δ then .ok (ctxMark Γ x false) else .error (.copyOfLinear x)
      else .error (.movedBinding x)
    | none => .error (.unknownBinding x)
  | .move x => match AList.lookup Γ x with
    | some e =>
      if e.live then
        if e.ty.isCopy Δ then .error (.moveOfCopy x) else .ok (ctxMark Γ x true)
      else .error (.movedBinding x)
    | none => .error (.unknownBinding x)

/-- Check each of the three field obligations of `PatOk` in order. -/
def checkPattern (d : StructDecl) (pat : List (Name × Binder)) : Except Reason Unit := do
  rejectFound (firstRepeated? (pat.map Prod.fst)) (.duplicatePatternField d.name)
  rejectFound (pat.find? (fun p => (AList.lookup d.fields p.1).isNone))
    (fun p => .unknownPatternField d.name p.1)
  rejectFound (d.fields.find? (fun q => (AList.lookup pat q.1).isNone))
    (fun q => .missingPatternField d.name q.1)

/-- Check uniqueness within the pattern, then freshness against the existing context. -/
def checkPatternBinders (Γ : Ctx) (pat : List (Name × Binder)) : Except Reason Unit := do
  let names := patNames pat
  rejectFound (firstRepeated? names) .repeatedPatternBinder
  rejectFound (names.find? (fun x => (AList.lookup Γ x).isSome)) .patternBinderAlreadyBound

/-- Read atoms in evaluation order and report the exact rejected read at its slot. -/
def readAtoms (Δ : Decls) (Γ : Ctx) (slot : Nat) : List Atom → Except Fault Ctx
  | [] => .ok Γ
  | a :: as => match useAtom Δ Γ a with
    | .ok Γ₁ => readAtoms Δ Γ₁ (slot + 1) as
    | .error reason => .error (.operand slot, reason)

/-- Check typing and reads before testing arithmetic evidence in the pre-read context. -/
def checkStmtExprWith (evidence : Ctx → Expr → Bool) (Δ : Decls) (Γ : Ctx) (t : Ty) (e : Expr) : Except Fault Ctx := do
  requireExprType Δ Γ.tys t e
  let next ← readAtoms Δ Γ 0 e.atoms
  if evidence Γ e then .ok next
  else .error (.operation, .additionOverflowUnproven)

abbrev checkStmtExpr := checkStmtExprWith admitted

/-- Check one statement, retaining its output context for the next statement. A binder's
freshness, a wildcard's disposal and a destructure's struct and pattern are reported at the
binder; the expression's obligations at the occurrence each names. -/
def checkStmtWith (evidence : Ctx → Expr → Bool) (Δ : Decls) (Γ : Ctx) : Stmt → Except Fault Ctx
  | .let_ (.name x) t e => do
    if Fresh Γ x then
      let next ← checkStmtExprWith evidence Δ Γ t e
      .ok ((x, { ty := t, live := true, used := false, known := knownExpr Γ e,
                 kfields := knownFields Γ e }) :: next)
    else .error (.binder, .duplicateBinding x)
  | .let_ .wild t e => do
    let next ← checkStmtExprWith evidence Δ Γ t e
    if t.isCopy Δ then .ok next else .error (.binder, .discardLinear t)
  | .letStruct s pat e => do
    let next ← checkStmtExprWith evidence Δ Γ (.struct s) e
    let some d := findDecl Δ s | .error (.binder, .unknownStruct s)
    (checkPattern d pat).mapError ((.binder, ·))
    (checkPatternBinders next pat).mapError ((.binder, ·))
    .ok (bindPat d (knownFields Γ e) pat next)

abbrev checkStmt := checkStmtWith admitted

/-- Check the obligations that remain at a return or abort. -/
def finishChecks (Δ : Decls) (atReturn : Bool) : Ctx → Except Reason Unit
  | [] => .ok ()
  | (x, entry) :: rest =>
    if atReturn && !entry.ty.isCopy Δ && entry.live then .error (.liveLinearBinding x)
    else if entry.used then finishChecks Δ atReturn rest
    else .error (.unusedBinding x)

/-- The terminator: a returned operand's type and read at its slot, then the finishing checks at
the statement. -/
def checkEnd (Δ : Decls) (Γ : Ctx) : Terminator → Except Fault Unit
  | .abort _ => (finishChecks Δ false Γ).mapError ((.operation, ·))
  | .ret r => do
    requireExprType Δ Γ.tys (.scalar (.int .u8)) (.atom r)
    let next ← (useAtom Δ Γ r).mapError ((.operand 0, ·))
    (finishChecks Δ true next).mapError ((.operation, ·))

/-- Successful statement checks establish the typing and safety of this emission.
Only addition has a dischargeable condition in this fragment. -/
def stmtDischarge (position : Nat) (Γ : Ctx) : Stmt → Option Discharge
  | .let_ _ (.scalar (.int t)) (.add l r) => some ⟨position, t, l, r, Γ⟩
  | _ => none

/-- A runtime check issues no evidence that could remove itself. -/
def ArithmeticPolicy.discharge : ArithmeticPolicy → Nat → Ctx → Stmt → Option Discharge
  | .static => stmtDischarge
  | .runtime => fun _ _ _ => none

/-- Visit each statement once. Discharges are returned in operation order and
only on whole-body success. -/
def checkCoreBodyWith (policy : ArithmeticPolicy) (Δ : Decls) (Γ : Ctx) (position : Nat) :
    List Stmt → Terminator → Except Refusal (List Discharge)
  | [], ending => match checkEnd Δ Γ ending with
    | .ok () => .ok []
    | .error (locus, reason) => .error (.atPosition position locus reason)
  | s :: ss, ending => match checkStmtWith policy.permits Δ Γ s with
    | .error (locus, reason) => .error (.atPosition position locus reason)
    | .ok Γ₁ => match checkCoreBodyWith policy Δ Γ₁ (position + 1) ss ending with
      | .error refusal => .error refusal
      | .ok tail => .ok ((policy.discharge position Γ s).toList ++ tail)

abbrev checkCoreBody := checkCoreBodyWith .static

/-- Reference specification for declaration priority. The index selects the
offending occurrence in the located declaration table. -/
noncomputable def checkDeclsFrom (seen : List Name) (index : Nat) : Decls → Except Refusal Unit
  | [] => .ok ()
  | d :: rest =>
    if d.name ∈ seen then .error (.duplicateStructName index d.name)
    else if d.name = ⟨"main"⟩ then .error (.reservedStructName index d.name)
    else do
      rejectFound (firstRepeated? (d.fields.map Prod.fst)) (.duplicateDeclaredField index d.name)
      checkDeclsFrom (d.name :: seen) (index + 1) rest

/-- A field check uses the same ordered novelty scan as the declaration table. -/
def checkDeclarationFieldsWork (index : Nat) (d : StructDecl) :
    WorkM (Except Refusal Unit) :=
  (NameTrie.indexDeclarationsWork (fun field : Name × STy => field.1)
    (fun _ field => .duplicateDeclaredField index d.name field.1)
    (fun _ _ => pure (.ok ())) .empty 0 d.fields).bind fun checked =>
      pure (checked.map (fun _ => ()))

def checkDeclarationFields (index : Nat) (d : StructDecl) : Except Refusal Unit × Nat :=
  let checked := checkDeclarationFieldsWork index d
  (checked.result, checked.cost)

def checkDeclarationWork (index : Nat) (d : StructDecl) : WorkM (Except Refusal Unit) :=
  if d.name = ⟨"main"⟩ then
    (WorkM.charge 1).bind fun _ => pure (.error (.reservedStructName index d.name))
  else
    (checkDeclarationFieldsWork index d).bind fun checked =>
      (WorkM.charge 1).bind fun _ => pure checked

def checkDeclaration (index : Nat) (d : StructDecl) : Except Refusal Unit × Nat :=
  let checked := checkDeclarationWork index d
  (checked.result, checked.cost)

def checkDeclsWithWork : Decls → Except Refusal Unit × Nat :=
  NameTrie.checkDeclarations (·.name)
    (fun index d => .duplicateStructName index d.name) checkDeclaration .empty 0

def checkDecls (decls : Decls) : Except Refusal Unit :=
  (checkDeclsWithWork decls).1

private theorem fields_eq_firstRepeated (index : Nat) (owner : Name)
    (fields : List (Name × STy)) (seen : NameTrie Unit) (names : List Name)
    (represented : seen.Represents names) (i : Nat) :
    (NameTrie.checkDeclarations (fun field : Name × STy => field.1)
      (fun _ field => Refusal.duplicateDeclaredField index owner field.1)
      (fun _ _ => (.ok (), 0)) seen i fields).1 =
      rejectFound (firstRepeated? (fields.map Prod.fst) names) (Refusal.duplicateDeclaredField index owner) := by
  induction fields generalizing seen names i with
  | nil => rfl
  | cons d rest ih =>
    simp only [NameTrie.checkDeclarations_cons, represented d.1, decide_eq_true_eq,
      List.map_cons, firstRepeated?]
    by_cases h : d.1 ∈ names
    · simp [h, rejectFound]
    · simp only [h, ↓reduceIte]
      exact ih _ (d.1 :: names) (represented.insert _) (i + 1)

private theorem checkDeclsTrie_eq_reference (decls : Decls) (seen : NameTrie Unit)
    (names : List Name) (represented : seen.Represents names) (i : Nat) :
    (NameTrie.checkDeclarations (fun d : StructDecl => d.name)
      (fun index d => .duplicateStructName index d.name) checkDeclaration seen i decls).1 =
      checkDeclsFrom names i decls := by
  induction decls generalizing seen names i with
  | nil => rfl
  | cons d rest ih =>
    simp only [NameTrie.checkDeclarations_cons, represented d.name, decide_eq_true_eq,
      checkDeclsFrom]
    by_cases h : d.name ∈ names
    · simp [h]
    · simp only [h, ↓reduceIte, checkDeclaration, checkDeclarationWork]
      by_cases hm : d.name = ⟨"main"⟩
      · simp [hm, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
      · simp only [hm, ↓reduceIte, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
        have hf := fields_eq_firstRepeated i d.name d.fields .empty [] NameTrie.represents_empty 0
        change (checkDeclarationFields i d).1 = _ at hf
        cases hc : checkDeclarationFields i d with
        | mk result work =>
          cases result with
          | error err =>
            have result := congrArg Prod.fst hc
            change (checkDeclarationFieldsWork i d).result = .error err at result
            simp [result, hc, ← hf, bind, Except.bind]
          | ok u =>
            cases u
            have result := congrArg Prod.fst hc
            change (checkDeclarationFieldsWork i d).result = .ok () at result
            simp only [result, hc, ← hf, bind, Except.bind]
            exact ih _ (d.name :: names) (represented.insert _) (i + 1)

theorem checkDecls_eq_reference (decls : Decls) : checkDecls decls = checkDeclsFrom [] 0 decls :=
  checkDeclsTrie_eq_reference decls .empty [] NameTrie.represents_empty 0

@[simp] theorem checkDecls_nil : checkDecls [] = .ok () := rfl

/-- The declaration scan pays once per declaration and once per field name.
The closed Core entry bounds, which also include the body checks, are
`StageInterface.staticEntryBudget` and `Admission.checkedEntryBudget`. -/
theorem checkDeclaration_work_le (i : Nat) (d : StructDecl) :
    (checkDeclaration i d).2 ≤
      1 + (d.fields.map fun field => NameTrie.declarationBudget field.1).sum := by
  unfold checkDeclaration checkDeclarationWork
  split
  · exact Nat.le_add_right _ _
  · have fields := NameTrie.checkDeclarations_work_le
      (fun field : Name × STy => field.1)
      (fun _ field => Refusal.duplicateDeclaredField i d.name field.1)
      (fun _ _ => (.ok (), 0)) (fun _ => 0) (fun _ _ => Nat.le_refl _) .empty 0 d.fields
    simp only [Nat.add_zero] at fields
    change (checkDeclarationFields i d).2 + 1 ≤ _
    change (checkDeclarationFields i d).2 ≤ _ at fields
    omega

theorem checkDecls_work_le (decls : Decls) :
    (checkDeclsWithWork decls).2 ≤ (decls.map fun d =>
      NameTrie.declarationBudget d.name +
        (1 + (d.fields.map fun field => NameTrie.declarationBudget field.1).sum)).sum :=
  NameTrie.checkDeclarations_work_le _ _ _ _ checkDeclaration_work_le .empty 0 decls

/-- The reference list-context Core checker for the straight-line fragment. -/
def checkProgramWith (policy : ArithmeticPolicy) (p : Program) : Except Refusal (List Discharge) :=
  match checkDecls p.decls with
  | .ok () => checkCoreBodyWith policy p.decls [] 0 p.body p.ending
  | .error reason => .error reason

abbrev checkProgram := checkProgramWith .static

/-- The statements `ss` are admitted in turn from `Γ`, leaving `Γ'`. -/
def AdmitsPrefix (evidence : Ctx → Expr → Bool) (Δ : Decls) : Ctx → List Stmt → Ctx → Prop
  | Γ, [], Γ' => Γ' = Γ
  | Γ, s :: ss, Γ' => ∃ Γ₁, checkStmtWith evidence Δ Γ s = .ok Γ₁ ∧ AdmitsPrefix evidence Δ Γ₁ ss Γ'

/-- The statement at a position, or the terminator past the last statement, is refused. -/
def RefusedAt (evidence : Ctx → Expr → Bool) (Δ : Decls) (Γ : Ctx) (ending : Terminator) :
    Option Stmt → Fault → Prop
  | some s, fault => checkStmtWith evidence Δ Γ s = .error fault
  | none, fault => checkEnd Δ Γ ending = .error fault

/-- The checker's own account of its first refusal: the first refused declaration (`checkDecls`,
by index); otherwise the earliest refused Core position `k`, where every statement before `k` is
admitted and the statement at `k`, or the terminator when `k` is the body's length, is refused
(`checkProgramWith_error_iff`, `ConcreteSpec/Proofs/Checker.lean`). It is stated with the checker,
so it is a proof step, not the specification: `CoreRefused` (`Spec/Slice1Refusal.lean`) states the
refusal a program owes with the judgments alone, and `checkProgramWith_error_iff_refused`
(`Proofs/CoreRefusal.lean`) proves the checker meets it. -/
def CoreFirstRefusal (policy : ArithmeticPolicy) (p : Program) (r : Refusal) : Prop :=
  checkDecls p.decls = .error r ∨
    (checkDecls p.decls = .ok () ∧ ∃ k Γ locus reason, k ≤ p.body.length ∧
      AdmitsPrefix policy.permits p.decls [] (p.body.take k) Γ ∧
      RefusedAt policy.permits p.decls Γ p.ending p.body[k]? (locus, reason) ∧
      r = .atPosition k locus reason)

/-- Boolean view of admission for existing spec examples. -/
def bodyOkB (Δ : Decls) (Γ : Ctx) (ss : List Stmt) (r : Terminator) : Bool :=
  (checkCoreBody Δ Γ 0 ss r).isOk

/-- Boolean view of admission for existing callers. -/
def check (p : Program) : Bool := (checkProgram p).isOk

/-- Q8.2, OD62, OD84 and OD138. Core admission checks nominal types, ownership,
binding use, arithmetic evidence and the body's terminator. -/
def ProgramPermitted (p : Program) : Prop := check p = true

end ConcreteSpec

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.AdmitsPrefix.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.AdmitsPrefix.eq_2
#guard_msgs (drop info) in #print axioms ConcreteSpec.AdmitsPrefix.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.ArithmeticPolicy.discharge.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.bodyOkB.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.check.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkCoreBodyWith.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkDecls.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkDeclsFrom.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkEnd.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkFieldTypes.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkFields.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkPattern.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkPatternBinders.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkProgramWith.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkProgram.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkStmtExprWith.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.checkStmtWith.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.finishChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.firstRepeated?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.inferAddOperand.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.inferAddOperand._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.inferAddOperand._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.inferAtomType.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.inferExprType.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.readAtoms.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.rejectFound.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.requireExprType.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Expr.resultLocus.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Expr.resultLocus.eq_2
#guard_msgs (drop info) in #print axioms ConcreteSpec.Expr.resultLocus._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.stmtDischarge._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.stmtDischarge._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.useAtom.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.RefusedAt.eq_1
