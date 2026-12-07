import Concrete.Frontend.Work
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Proofs.Basics

/-! # Structural work bound for Core admission (brief-v2 step 5)

`checkProgramWithW` mirrors `ConcreteSpec.checkProgramWith` step for step on the compiler's
step-metered checker (`Validation.Checker`), with the conventions of `Concrete.Frontend.Work`: one
step per inspected constructor and per list element a lookup, membership, search or update visits.
An opaque linear pass (`Ctx.tys`, `Expr.atoms`, `patNames`) is charged one step per row before it
runs, as the SSA checker's `chargeRows` does. Evidence is the policy's own test: the static policy's
`admitted` with its context lookups, the runtime policy's constant.

- `checkProgramWithW_outcome`: the metered checker reaches `checkProgramWith`'s result, the
  discharges or the refusal.
- `checkProgramWithW_cost`: its cost is at most `coreUnits p * coreScan p`, the program's written
  units times its longest scan. -/

namespace Concrete.Frontend.Work

open Concrete.Validation
open ConcreteSpec ConcreteSpec.Core
open Admission (AtomTypeFailure Reason Refusal Discharge)

variable {R R' α β κ : Type}

/-! ## Metered scans and refusal renaming -/

/-- Rename a metered computation's refusal; the steps are unchanged. -/
def mapReject (f : R → R') : Work R α → Work R' α
  | .pure value => .pure value
  | .reject r site => .reject (f r) site
  | .step next => .step fun () => mapReject f (next ())

theorem mapReject_outcome (f : R → R') (check : Work R α) :
    (mapReject f check).outcome = match check.outcome with
      | .ok value => .ok value
      | .reject r site => .reject (f r) site
      | .outOfBudget => .outOfBudget := by
  induction check with
  | pure value => rfl
  | reject r site => rfl
  | step next ih => exact ih ()

theorem mapReject_cost (f : R → R') (check : Work R α) : (mapReject f check).cost = check.cost := by
  induction check with
  | pure value => rfl
  | reject r site => rfl
  | step next ih => simp only [mapReject, Checker.cost, ih ()]

theorem verdictOf_mapError (f : R → R') (result : Except R α) :
    verdictOf (result.mapError f) = match verdictOf result with
      | .ok value => .ok value
      | .reject r site => .reject (f r) site
      | .outOfBudget => .outOfBudget := by
  cases result <;> rfl

/-- One step per row, charged before an opaque linear pass over the rows. -/
def chargeRows : List β → Work R Unit
  | [] => .pure ()
  | _ :: rows => .step fun () => chargeRows rows

theorem chargeRows_outcome (rows : List β) : (chargeRows (R := R) rows).outcome = .ok () := by
  induction rows with
  | nil => rfl
  | cons _ rows ih => exact ih

theorem chargeRows_cost (rows : List β) : (chargeRows (R := R) rows).cost = rows.length := by
  induction rows with
  | nil => rfl
  | cons _ rows ih => simp [chargeRows, Checker.cost, ih]

/-- `AList.lookup`: one step per entry visited and one for the end of the list. -/
def alookupW [DecidableEq κ] : AList κ α → κ → Work R (Option α)
  | [], _ => .step fun () => .pure none
  | (k', a) :: l, k => .step fun () => if k' = k then .pure (some a) else alookupW l k

theorem alookupW_outcome [DecidableEq κ] (l : AList κ α) (k : κ) :
    (alookupW (R := R) l k).outcome = .ok (AList.lookup l k) := by
  induction l with
  | nil => rfl
  | cons head l ih =>
    obtain ⟨k', a⟩ := head
    by_cases h : k' = k <;> simp [alookupW, AList.lookup, Checker.outcome, h, ih]

theorem alookupW_cost [DecidableEq κ] (l : AList κ α) (k : κ) :
    (alookupW (R := R) l k).cost ≤ l.length + 1 := by
  induction l with
  | nil => simp [alookupW, Checker.cost]
  | cons head l ih =>
    obtain ⟨k', a⟩ := head
    simp only [alookupW, Checker.cost, List.length_cons]
    split
    · simp [Checker.cost]
    · omega

/-- `AList.update`: one step per entry visited and one for the end of the list. -/
def aupdateW [DecidableEq κ] : AList κ α → κ → (α → α) → Work R (AList κ α)
  | [], _, _ => .step fun () => .pure []
  | (k', a) :: l, k, f => .step fun () =>
    if k' = k then .pure ((k', f a) :: l)
    else (aupdateW l k f).bind fun l' => .pure ((k', a) :: l')

theorem aupdateW_outcome [DecidableEq κ] (l : AList κ α) (k : κ) (f : α → α) :
    (aupdateW (R := R) l k f).outcome = .ok (AList.update l k f) := by
  induction l with
  | nil => rfl
  | cons head l ih =>
    obtain ⟨k', a⟩ := head
    by_cases h : k' = k
    · simp [aupdateW, AList.update, Checker.outcome, h]
    · simp [aupdateW, AList.update, Checker.outcome, h, Checker.outcome_bind, ih]

theorem aupdateW_cost [DecidableEq κ] (l : AList κ α) (k : κ) (f : α → α) :
    (aupdateW (R := R) l k f).cost ≤ l.length + 1 := by
  induction l with
  | nil => simp [aupdateW, Checker.cost]
  | cons head l ih =>
    obtain ⟨k', a⟩ := head
    simp only [aupdateW, Checker.cost, List.length_cons]
    split
    · simp [Checker.cost]
    · have := Checker.cost_bind_le (check := aupdateW (R := R) l k f)
        (next := fun l' => (.pure ((k', a) :: l') : Work R (AList κ α))) ih (rest := 0)
        fun _ _ => by simp [Checker.cost]
      omega

/-- Search with a metered test: one step per element visited and one for the end of the list,
plus the test's own work. -/
def findMW (test : α → Work R Bool) : List α → Work R (Option α)
  | [] => .step fun () => .pure none
  | a :: l => .step fun () => (test a).bind fun found => if found then .pure (some a) else findMW test l

theorem findMW_outcome (test : α → Work R Bool) (p : α → Bool)
    (agrees : ∀ a, (test a).outcome = .ok (p a)) (l : List α) :
    (findMW test l).outcome = .ok (l.find? p) := by
  induction l with
  | nil => rfl
  | cons a l ih =>
    simp only [findMW, Checker.outcome, Checker.outcome_bind, agrees, List.find?_cons]
    cases p a <;> simp [Checker.outcome, ih]

theorem findMW_cost (test : α → Work R Bool) {c : Nat} (bounded : ∀ a, (test a).cost ≤ c)
    (l : List α) : (findMW test l).cost ≤ (l.length + 1) * (c + 1) := by
  induction l with
  | nil => simp [findMW, Checker.cost]
  | cons a l ih =>
    simp only [findMW, Checker.cost, List.length_cons]
    rw [Nat.add_mul (l.length + 1) 1, Nat.one_mul]
    refine Nat.le_trans (Nat.succ_le_succ (Checker.cost_bind_le (bounded a)
      (rest := (l.length + 1) * (c + 1)) fun found _ => ?_)) (by omega)
    cases found
    · exact ih
    · simp [Checker.cost]

/-- A search whose test is pure: one step per element visited and one for the end. -/
abbrev findW (p : α → Bool) (l : List α) : Work R (Option α) := findMW (fun a => .pure (p a)) l

theorem findW_outcome (p : α → Bool) (l : List α) : (findW (R := R) p l).outcome = .ok (l.find? p) :=
  findMW_outcome _ p (fun _ => rfl) l

theorem findW_cost (p : α → Bool) (l : List α) : (findW (R := R) p l).cost ≤ l.length + 1 := by
  have := findMW_cost (R := R) (fun a => .pure (p a)) (c := 0) (fun _ => Nat.le_refl 0) l
  simpa using this

/-- `firstRepeated?`: one step per element visited, plus a membership scan of the elements seen. -/
def firstRepeatedW [DecidableEq α] : List α → List α → Work R (Option α)
  | [], _ => .step fun () => .pure none
  | x :: rest, seen => .step fun () => (memW x seen).bind fun repeated =>
    if repeated then .pure (some x) else firstRepeatedW rest (x :: seen)

theorem firstRepeatedW_outcome [DecidableEq α] (xs seen : List α) :
    (firstRepeatedW (R := R) xs seen).outcome = .ok (firstRepeated? xs seen) := by
  induction xs generalizing seen with
  | nil => rfl
  | cons x rest ih =>
    simp only [firstRepeatedW, firstRepeated?, Checker.outcome, Checker.outcome_bind, memW_outcome]
    by_cases h : x ∈ seen <;> simp [h, Checker.outcome, ih]

theorem firstRepeatedW_cost [DecidableEq α] (xs seen : List α) :
    (firstRepeatedW (R := R) xs seen).cost ≤ (xs.length + 1) * (xs.length + seen.length + 2) := by
  induction xs generalizing seen with
  | nil => simp [firstRepeatedW, Checker.cost]
  | cons x rest ih =>
    simp only [firstRepeatedW, Checker.cost, List.length_cons]
    have e : (rest.length + 1 + 1) * (rest.length + 1 + seen.length + 2) =
        (rest.length + 1) * (rest.length + (seen.length + 1) + 2) + (rest.length + 1 + seen.length + 2) := by
      rw [Nat.add_mul (rest.length + 1) 1, Nat.one_mul]; congr 2; omega
    rw [e]
    refine Nat.le_trans (Nat.succ_le_succ (Checker.cost_bind_le (memW_cost x seen)
      (rest := (rest.length + 1) * (rest.length + (seen.length + 1) + 2)) fun repeated _ => ?_)) (by omega)
    cases repeated
    · simpa using ih (x :: seen)
    · simp [Checker.cost]

/-! ## The metered Core checker -/

def inferAtomTypeW (Γ : TyCtx) : Atom → Work AtomTypeFailure Ty
  | .int t n => .step fun () => if t.inRange n then .pure (.scalar (.int t)) else refuse (.outOfRange t n)
  | .bool _ => .step fun () => .pure (.scalar .bool)
  | .copy x | .move x => .step fun () => (alookupW Γ x).bind fun
    | some ty => .pure ty
    | none => refuse (.unbound x)

def inferAddOperandW (Γ : TyCtx) (a : Atom) : Work Reason ConcreteSpec.IntTy :=
  (mapReject (fun cause => .additionOperandType a (.atomFailure cause)) (inferAtomTypeW Γ a)).bind fun
    | .scalar (.int t) => .pure t
    | actual => refuse (.additionOperandType a (.wrongType actual))

def checkFieldTypesW (Γ : TyCtx) (d : StructDecl) : List (Name × Atom) → Work Reason Unit
  | [] => .step fun () => .pure ()
  | (field, atom) :: rest => .step fun () => (alookupW d.fields field).bind fun
    | none => refuse (.unknownStructField d.name field)
    | some expected =>
      (mapReject (fun cause => .structFieldType d.name field atom expected (.atomFailure cause))
        (inferAtomTypeW Γ atom)).bind fun actual =>
      if actual = .scalar expected then checkFieldTypesW Γ d rest
      else refuse (.structFieldType d.name field atom expected (.wrongType actual))

/-- Refuse with the found item, if any. -/
def rejectFoundW {ε : Type} (found : Option α) (reason : α → ε) : Work ε Unit :=
  match found with
  | none => .pure ()
  | some item => refuse (reason item)

def checkFieldsW (Γ : TyCtx) (d : StructDecl) (fs : List (Name × Atom)) : Work Reason Unit :=
  (chargeRows fs).bind fun () =>
  (firstRepeatedW (fs.map Prod.fst) []).bind fun found =>
  (rejectFoundW found (.duplicateStructInitializer d.name)).bind fun () =>
  (checkFieldTypesW Γ d fs).bind fun () =>
  (findMW (fun q => (alookupW fs q.1).bind fun v => .pure v.isNone) d.fields).bind fun missing =>
  rejectFoundW missing (fun q => .missingStructField d.name q.1)

def findDeclW (Δ : Decls) (s : Name) : Work R (Option StructDecl) := findW (fun d => d.name == s) Δ

def inferExprTypeW (Δ : Decls) (Γ : TyCtx) : Expr → Work Reason Ty
  | .atom a => .step fun () => mapReject (fun
    | .unbound x => .unknownBinding x
    | .outOfRange t n => .literalOutOfRange t n) (inferAtomTypeW Γ a)
  | .add l r => .step fun () =>
    (inferAddOperandW Γ l).bind fun lt =>
    (inferAddOperandW Γ r).bind fun rt =>
    if lt = rt then .pure (.scalar (.int lt)) else refuse (.additionTypeMismatch l r lt rt)
  | .mk s fs => .step fun () => (findDeclW Δ s).bind fun
    | none => refuse (.unknownStruct s)
    | some d => (checkFieldsW Γ d fs).bind fun () => .pure (.struct s)

def requireExprTypeW (Δ : Decls) (Γ : TyCtx) (expected : Ty) (e : Expr) : Work Reason Unit :=
  (inferExprTypeW Δ Γ e).bind fun actual =>
  if actual = expected then .pure () else refuse (.expressionType expected actual)

def isCopyW (Δ : Decls) : Ty → Work R Bool
  | .scalar _ => .step fun () => .pure true
  | .struct s => .step fun () => (findDeclW Δ s).bind fun
    | some d => .pure d.copy
    | none => .pure false

def useAtomW (Δ : Decls) (Γ : Ctx) : Atom → Work Reason Ctx
  | .int _ _ | .bool _ => .step fun () => .pure Γ
  | .copy x => .step fun () => (alookupW Γ x).bind fun
    | some e =>
      if e.live then (isCopyW Δ e.ty).bind fun copy =>
        if copy then aupdateW Γ x (Entry.read false) else refuse (.copyOfLinear x)
      else refuse (.movedBinding x)
    | none => refuse (.unknownBinding x)
  | .move x => .step fun () => (alookupW Γ x).bind fun
    | some e =>
      if e.live then (isCopyW Δ e.ty).bind fun copy =>
        if copy then refuse (.moveOfCopy x) else aupdateW Γ x (Entry.read true)
      else refuse (.movedBinding x)
    | none => refuse (.unknownBinding x)

def checkPatternW (d : StructDecl) (pat : List (Name × Binder)) : Work Reason Unit :=
  (chargeRows pat).bind fun () =>
  (firstRepeatedW (pat.map Prod.fst) []).bind fun found =>
  (rejectFoundW found (.duplicatePatternField d.name)).bind fun () =>
  (findMW (fun p => (alookupW d.fields p.1).bind fun v => .pure v.isNone) pat).bind fun unknown =>
  (rejectFoundW unknown (fun p => .unknownPatternField d.name p.1)).bind fun () =>
  (findMW (fun q => (alookupW pat q.1).bind fun v => .pure v.isNone) d.fields).bind fun missing =>
  rejectFoundW missing (fun q => .missingPatternField d.name q.1)

def checkPatternBindersW (Γ : Ctx) (pat : List (Name × Binder)) : Work Reason Unit :=
  (chargeRows pat).bind fun () =>
  (firstRepeatedW (patNames pat) []).bind fun found =>
  (rejectFoundW found .repeatedPatternBinder).bind fun () =>
  (findMW (fun x => (alookupW Γ x).bind fun v => .pure v.isSome) (patNames pat)).bind fun bound =>
  rejectFoundW bound .patternBinderAlreadyBound

def readAtomsW (Δ : Decls) (Γ : Ctx) : List Atom → Work Reason Ctx
  | [] => .step fun () => .pure Γ
  | a :: as => .step fun () => (useAtomW Δ Γ a).bind fun Γ₁ => readAtomsW Δ Γ₁ as

def atomBoundsW (Γ : Ctx) : Atom → Work R (Option (ConcreteSpec.IntTy × Int × Int))
  | .copy x => .step fun () => (alookupW Γ x).bind fun
    | some e => .pure (match e.ty, e.known with
      | .scalar (.int t), some (.int _ n) => some (t, n, n)
      | .scalar (.int t), _ => some (t, t.min, t.max)
      | _, _ => none)
    | none => .pure none
  | a => .step fun () => .pure (atomBounds Γ a)

/-- The policy's evidence test: `admitted` with its lookups, or the runtime policy's constant. -/
def evidenceW (policy : ArithmeticPolicy) (Γ : Ctx) (e : Expr) : Work R Bool :=
  match policy, e with
  | .runtime, _ => .step fun () => .pure true
  | .static, .add l r => .step fun () =>
    (atomBoundsW Γ l).bind fun lb => (atomBoundsW Γ r).bind fun rb =>
    .pure (match lb, rb with
      | some (t, a, b), some (t', c, d) => decide (t = t' ∧ t.min ≤ a + c ∧ b + d ≤ t.max)
      | _, _ => false)
  | .static, _ => .step fun () => .pure true

def checkStmtExprWithW (policy : ArithmeticPolicy) (Δ : Decls) (Γ : Ctx) (t : Ty) (e : Expr) :
    Work Reason Ctx :=
  (chargeRows Γ).bind fun () =>
  (requireExprTypeW Δ Γ.tys t e).bind fun () =>
  (chargeRows e.atoms).bind fun () =>
  (readAtomsW Δ Γ e.atoms).bind fun next =>
  (evidenceW policy Γ e).bind fun ok =>
  if ok then .pure next else refuse .additionOverflowUnproven

def knownAtomW (Γ : Ctx) : Atom → Work R (Option Scalar)
  | .copy x => .step fun () => (alookupW Γ x).bind fun found => .pure (found.bind Entry.known)
  | a => .step fun () => .pure (knownAtom Γ a)

def knownExprW (Γ : Ctx) : Expr → Work R (Option Scalar)
  | .atom a => knownAtomW Γ a
  | .add l r => (knownAtomW Γ l).bind fun kl => (knownAtomW Γ r).bind fun kr =>
    .pure (match kl, kr with
      | some (.int t a), some (.int t' b) =>
        if t = t' ∧ t.inRange (a + b) = true then some (.int t (a + b)) else none
      | _, _ => none)
  | .mk _ _ => .step fun () => .pure none

def knownFieldsW (Γ : Ctx) : Expr → Work R (List (Name × Option Scalar))
  | .atom (.copy x) | .atom (.move x) => .step fun () => (alookupW Γ x).bind fun
    | some e => .pure e.kfields
    | none => .pure []
  | .atom _ | .add _ _ => .step fun () => .pure []
  | .mk _ fs => .step fun () => mapKnownW Γ fs
where
  mapKnownW (Γ : Ctx) : List (Name × Atom) → Work R (List (Name × Option Scalar))
    | [] => .pure []
    | (f, a) :: rest => (knownAtomW Γ a).bind fun k =>
      (mapKnownW Γ rest).bind fun tail => .pure ((f, k) :: tail)

def bindPatW (d : StructDecl) (K : List (Name × Option Scalar)) :
    List (Name × Binder) → Ctx → Work R Ctx
  | [], Γ => .step fun () => .pure Γ
  | (_, .wild) :: rest, Γ => .step fun () => bindPatW d K rest Γ
  | (f, .name x) :: rest, Γ => .step fun () => (alookupW d.fields f).bind fun
    | some st => (alookupW K f).bind fun fact =>
      bindPatW d K rest ((x, { ty := .scalar st, live := true, used := false, known := fact.bind id }) :: Γ)
    | none => bindPatW d K rest Γ

def checkStmtWithW (policy : ArithmeticPolicy) (Δ : Decls) (Γ : Ctx) : Stmt → Work Reason Ctx
  | .let_ (.name x) t e => .step fun () => (alookupW Γ x).bind fun
    | some _ => refuse (.duplicateBinding x)
    | none =>
      (checkStmtExprWithW policy Δ Γ t e).bind fun next =>
      (knownExprW Γ e).bind fun known =>
      (knownFieldsW Γ e).bind fun kfields =>
      .pure ((x, { ty := t, live := true, used := false, known := known, kfields := kfields }) :: next)
  | .let_ .wild t e => .step fun () =>
    (checkStmtExprWithW policy Δ Γ t e).bind fun next =>
    (isCopyW Δ t).bind fun copy =>
    if copy then .pure next else refuse (.discardLinear t)
  | .letStruct s pat e => .step fun () =>
    (checkStmtExprWithW policy Δ Γ (.struct s) e).bind fun next =>
    (findDeclW Δ s).bind fun
    | none => refuse (.unknownStruct s)
    | some d =>
      (checkPatternW d pat).bind fun () =>
      (checkPatternBindersW next pat).bind fun () =>
      (knownFieldsW Γ e).bind fun K =>
      bindPatW d K pat next

def finishChecksW (Δ : Decls) (atReturn : Bool) : Ctx → Work Reason Unit
  | [] => .step fun () => .pure ()
  | (x, entry) :: rest => .step fun () => (isCopyW Δ entry.ty).bind fun copy =>
    if atReturn && !copy && entry.live then refuse (.liveLinearBinding x)
    else if entry.used then finishChecksW Δ atReturn rest
    else refuse (.unusedBinding x)

def checkEndW (Δ : Decls) (Γ : Ctx) : Terminator → Work Reason Unit
  | .abort _ => .step fun () => finishChecksW Δ false Γ
  | .ret r => .step fun () =>
    (chargeRows Γ).bind fun () =>
    (requireExprTypeW Δ Γ.tys (.scalar (.int .u8)) (.atom r)).bind fun () =>
    (useAtomW Δ Γ r).bind fun next =>
    finishChecksW Δ true next

def checkCoreBodyWithW (policy : ArithmeticPolicy) (Δ : Decls) (Γ : Ctx) (position : Nat) :
    List Stmt → Terminator → Work Refusal (List Discharge)
  | [], ending => .step fun () =>
    (mapReject (.atPosition position) (checkEndW Δ Γ ending)).bind fun () => .pure []
  | s :: ss, ending => .step fun () =>
    (mapReject (.atPosition position) (checkStmtWithW policy Δ Γ s)).bind fun Γ₁ =>
    (checkCoreBodyWithW policy Δ Γ₁ (position + 1) ss ending).bind fun tail =>
    .pure ((policy.discharge position Γ s).toList ++ tail)

def checkDeclsFromW (seen : List Name) (index : Nat) : Decls → Work Refusal Unit
  | [] => .step fun () => .pure ()
  | d :: rest => .step fun () => (memW d.name seen).bind fun repeated =>
    if repeated then refuse (.duplicateStructName index d.name)
    else if d.name = ⟨"main"⟩ then refuse (.reservedStructName index d.name)
    else (chargeRows d.fields).bind fun () =>
      (firstRepeatedW (d.fields.map Prod.fst) []).bind fun found =>
      (rejectFoundW found (.duplicateDeclaredField index d.name)).bind fun () =>
      checkDeclsFromW (d.name :: seen) (index + 1) rest

/-- `checkProgramWith`, metered. -/
def checkProgramWithW (policy : ArithmeticPolicy) (p : Program) : Work Refusal (List Discharge) :=
  (checkDeclsFromW [] 0 p.decls).bind fun () => checkCoreBodyWithW policy p.decls [] 0 p.body p.ending

/-! ## Same result -/

section Outcome
open Checker (outcome_bind)

theorem inferAtomTypeW_outcome (Γ : TyCtx) (a : Atom) :
    (inferAtomTypeW Γ a).outcome = verdictOf (inferAtomType Γ a) := by
  cases a with
  | int t n => by_cases h : t.inRange n <;> simp [inferAtomTypeW, inferAtomType, h, Checker.outcome, verdictOf, refuse]
  | bool b => rfl
  | copy x =>
    simp only [inferAtomTypeW, inferAtomType, Checker.outcome, outcome_bind, alookupW_outcome]
    cases AList.lookup Γ x <;> rfl
  | move x =>
    simp only [inferAtomTypeW, inferAtomType, Checker.outcome, outcome_bind, alookupW_outcome]
    cases AList.lookup Γ x <;> rfl

theorem inferAddOperandW_outcome (Γ : TyCtx) (a : Atom) :
    (inferAddOperandW Γ a).outcome = verdictOf (inferAddOperand Γ a) := by
  simp only [inferAddOperandW, inferAddOperand, outcome_bind, mapReject_outcome, inferAtomTypeW_outcome]
  cases inferAtomType Γ a with
  | error cause => rfl
  | ok ty =>
    rcases ty with (⟨_ | _⟩ | _) <;> rfl

theorem checkFieldTypesW_outcome (Γ : TyCtx) (d : StructDecl) (fs : List (Name × Atom)) :
    (checkFieldTypesW Γ d fs).outcome = verdictOf (checkFieldTypes Γ d fs) := by
  induction fs with
  | nil => rfl
  | cons head rest ih =>
    obtain ⟨field, atom⟩ := head
    simp only [checkFieldTypesW, checkFieldTypes, Checker.outcome, outcome_bind, alookupW_outcome]
    cases AList.lookup d.fields field with
    | none => rfl
    | some expected =>
      simp only [outcome_bind, mapReject_outcome, inferAtomTypeW_outcome, Except.mapError,
        bind, Except.bind]
      cases inferAtomType Γ atom with
      | error cause => rfl
      | ok actual =>
        by_cases h : actual = .scalar expected
        · simp only [verdictOf, h, ↓reduceIte]
          exact ih
        · simp [h, verdictOf, refuse, Checker.outcome]

theorem rejectFoundW_outcome {ε : Type} (found : Option α) (reason : α → ε) :
    (rejectFoundW found reason).outcome = verdictOf (rejectFound found reason) := by
  cases found <;> rfl

theorem checkFieldsW_outcome (Γ : TyCtx) (d : StructDecl) (fs : List (Name × Atom)) :
    (checkFieldsW Γ d fs).outcome = verdictOf (checkFields Γ d fs) := by
  simp only [checkFieldsW, checkFields, outcome_bind, chargeRows_outcome, firstRepeatedW_outcome,
    bind, Except.bind]
  rw [rejectFoundW_outcome]
  cases rejectFound (firstRepeated? (fs.map Prod.fst)) (Reason.duplicateStructInitializer d.name) with
  | error r => rfl
  | ok u =>
    simp only [verdictOf, checkFieldTypesW_outcome]
    cases checkFieldTypes Γ d fs with
    | error r => rfl
    | ok u =>
      simp only
      rw [findMW_outcome _ (fun q => (AList.lookup fs q.1).isNone)
        (fun q => by simp [outcome_bind, alookupW_outcome, Checker.outcome])]
      exact rejectFoundW_outcome _ _

theorem findDeclW_outcome (Δ : Decls) (s : Name) :
    (findDeclW (R := R) Δ s).outcome = .ok (findDecl Δ s) := findW_outcome _ _

theorem inferExprTypeW_outcome (Δ : Decls) (Γ : TyCtx) (e : Expr) :
    (inferExprTypeW Δ Γ e).outcome = verdictOf (inferExprType Δ Γ e) := by
  cases e with
  | atom a =>
    simp only [inferExprTypeW, inferExprType, Checker.outcome, mapReject_outcome,
      inferAtomTypeW_outcome, verdictOf_mapError]
    cases inferAtomType Γ a with
    | ok ty => rfl
    | error cause => cases cause <;> rfl
  | add l r =>
    simp only [inferExprTypeW, inferExprType, Checker.outcome, outcome_bind, inferAddOperandW_outcome,
      bind, Except.bind]
    cases inferAddOperand Γ l with
    | error r => rfl
    | ok lt =>
      simp only [verdictOf]
      cases inferAddOperand Γ r with
      | error r => rfl
      | ok rt => by_cases h : lt = rt <;> simp [h, refuse, Checker.outcome]
  | mk s fs =>
    simp only [inferExprTypeW, inferExprType, Checker.outcome, outcome_bind, findDeclW_outcome]
    cases findDecl Δ s with
    | none => rfl
    | some d =>
      simp only [outcome_bind, checkFieldsW_outcome, bind, Except.bind]
      cases checkFields Γ d fs <;> rfl

theorem requireExprTypeW_outcome (Δ : Decls) (Γ : TyCtx) (expected : Ty) (e : Expr) :
    (requireExprTypeW Δ Γ expected e).outcome = verdictOf (requireExprType Δ Γ expected e) := by
  simp only [requireExprTypeW, requireExprType, outcome_bind, inferExprTypeW_outcome, bind, Except.bind]
  cases inferExprType Δ Γ e with
  | error r => rfl
  | ok actual => by_cases h : actual = expected <;> simp [h, verdictOf, refuse, Checker.outcome]

theorem isCopyW_outcome (Δ : Decls) (t : Ty) : (isCopyW (R := R) Δ t).outcome = .ok (t.isCopy Δ) := by
  cases t with
  | scalar st => rfl
  | struct s =>
    simp only [isCopyW, Ty.isCopy, Checker.outcome, outcome_bind, findDeclW_outcome]
    cases findDecl Δ s <;> rfl

theorem useAtomW_outcome (Δ : Decls) (Γ : Ctx) (a : Atom) :
    (useAtomW Δ Γ a).outcome = verdictOf (useAtom Δ Γ a) := by
  cases a with
  | int t n => rfl
  | bool b => rfl
  | copy x =>
    simp only [useAtomW, useAtom, Checker.outcome, outcome_bind, alookupW_outcome]
    cases AList.lookup Γ x with
    | none => rfl
    | some e =>
      by_cases hl : e.live
      · by_cases hc : e.ty.isCopy Δ
        · simp [hl, hc, outcome_bind, isCopyW_outcome, aupdateW_outcome, ctxMark, verdictOf]
        · simp [hl, hc, outcome_bind, isCopyW_outcome, verdictOf, refuse, Checker.outcome]
      · simp [hl, verdictOf, refuse, Checker.outcome]
  | move x =>
    simp only [useAtomW, useAtom, Checker.outcome, outcome_bind, alookupW_outcome]
    cases AList.lookup Γ x with
    | none => rfl
    | some e =>
      by_cases hl : e.live
      · by_cases hc : e.ty.isCopy Δ
        · simp [hl, hc, outcome_bind, isCopyW_outcome, verdictOf, refuse, Checker.outcome]
        · simp [hl, hc, outcome_bind, isCopyW_outcome, aupdateW_outcome, ctxMark, verdictOf]
      · simp [hl, verdictOf, refuse, Checker.outcome]

theorem checkPatternW_outcome (d : StructDecl) (pat : List (Name × Binder)) :
    (checkPatternW d pat).outcome = verdictOf (checkPattern d pat) := by
  simp only [checkPatternW, checkPattern, outcome_bind, chargeRows_outcome, firstRepeatedW_outcome,
    bind, Except.bind]
  rw [rejectFoundW_outcome]
  cases rejectFound (firstRepeated? (pat.map Prod.fst)) (Reason.duplicatePatternField d.name) with
  | error r => rfl
  | ok u =>
    simp only
    rw [findMW_outcome _ (fun p => (AList.lookup d.fields p.1).isNone)
      (fun p => by simp [outcome_bind, alookupW_outcome, Checker.outcome])]
    simp only
    rw [rejectFoundW_outcome]
    cases rejectFound (pat.find? fun p => (AList.lookup d.fields p.1).isNone)
      (fun p => Reason.unknownPatternField d.name p.1) with
    | error r => rfl
    | ok u =>
      simp only
      rw [findMW_outcome _ (fun q => (AList.lookup pat q.1).isNone)
        (fun q => by simp [outcome_bind, alookupW_outcome, Checker.outcome])]
      exact rejectFoundW_outcome _ _

theorem checkPatternBindersW_outcome (Γ : Ctx) (pat : List (Name × Binder)) :
    (checkPatternBindersW Γ pat).outcome = verdictOf (checkPatternBinders Γ pat) := by
  simp only [checkPatternBindersW, checkPatternBinders, outcome_bind, chargeRows_outcome,
    firstRepeatedW_outcome, bind, Except.bind]
  rw [rejectFoundW_outcome]
  cases rejectFound (firstRepeated? (patNames pat)) Reason.repeatedPatternBinder with
  | error r => rfl
  | ok u =>
    simp only
    rw [findMW_outcome _ (fun x => (AList.lookup Γ x).isSome)
      (fun x => by simp [outcome_bind, alookupW_outcome, Checker.outcome])]
    exact rejectFoundW_outcome _ _

theorem readAtomsW_outcome (Δ : Decls) (atoms : List Atom) :
    ∀ Γ, (readAtomsW Δ Γ atoms).outcome = verdictOf (readAtoms Δ Γ atoms) := by
  induction atoms with
  | nil => intro; rfl
  | cons a as ih =>
    intro Γ
    simp only [readAtomsW, readAtoms, Checker.outcome, outcome_bind, useAtomW_outcome]
    cases useAtom Δ Γ a with
    | error r => rfl
    | ok Γ₁ => exact ih Γ₁

theorem atomBoundsW_outcome (Γ : Ctx) (a : Atom) :
    (atomBoundsW (R := R) Γ a).outcome = .ok (atomBounds Γ a) := by
  cases a with
  | copy x =>
    simp only [atomBoundsW, atomBounds, Checker.outcome, outcome_bind, alookupW_outcome]
    cases AList.lookup Γ x <;> rfl
  | _ => rfl

theorem evidenceW_outcome (policy : ArithmeticPolicy) (Γ : Ctx) (e : Expr) :
    (evidenceW (R := R) policy Γ e).outcome = .ok (policy.permits Γ e) := by
  cases policy with
  | runtime => rfl
  | static =>
    cases e with
    | add l r =>
      simp only [evidenceW, ArithmeticPolicy.permits, admitted, Checker.outcome, outcome_bind,
        atomBoundsW_outcome]
      rfl
    | _ => rfl

theorem checkStmtExprWithW_outcome (policy : ArithmeticPolicy) (Δ : Decls) (Γ : Ctx) (t : Ty) (e : Expr) :
    (checkStmtExprWithW policy Δ Γ t e).outcome = verdictOf (checkStmtExprWith policy.permits Δ Γ t e) := by
  simp only [checkStmtExprWithW, checkStmtExprWith, outcome_bind, chargeRows_outcome,
    requireExprTypeW_outcome, bind, Except.bind]
  cases requireExprType Δ Γ.tys t e with
  | error r => rfl
  | ok u =>
    simp only [verdictOf, readAtomsW_outcome]
    cases readAtoms Δ Γ e.atoms with
    | error r => rfl
    | ok next =>
      simp only [evidenceW_outcome]
      cases policy.permits Γ e <;> simp [refuse, Checker.outcome]

theorem knownAtomW_outcome (Γ : Ctx) (a : Atom) : (knownAtomW (R := R) Γ a).outcome = .ok (knownAtom Γ a) := by
  cases a with
  | copy x => simp [knownAtomW, knownAtom, Checker.outcome, outcome_bind, alookupW_outcome]
  | _ => rfl

theorem knownExprW_outcome (Γ : Ctx) (e : Expr) : (knownExprW (R := R) Γ e).outcome = .ok (knownExpr Γ e) := by
  cases e with
  | atom a => exact knownAtomW_outcome Γ a
  | add l r => simp only [knownExprW, knownExpr, outcome_bind, knownAtomW_outcome]; rfl
  | mk s fs => rfl

theorem mapKnownW_outcome (Γ : Ctx) (fs : List (Name × Atom)) :
    (knownFieldsW.mapKnownW (R := R) Γ fs).outcome = .ok (AList.map (knownAtom Γ) fs) := by
  induction fs with
  | nil => rfl
  | cons head rest ih =>
    obtain ⟨f, a⟩ := head
    simp [knownFieldsW.mapKnownW, outcome_bind, knownAtomW_outcome, ih, AList.map, Checker.outcome]

theorem knownFieldsW_outcome (Γ : Ctx) (e : Expr) :
    (knownFieldsW (R := R) Γ e).outcome = .ok (knownFields Γ e) := by
  cases e with
  | atom a =>
    cases a with
    | copy x =>
      simp only [knownFieldsW, knownFields, knownFieldsAtom, Checker.outcome, outcome_bind, alookupW_outcome]
      cases AList.lookup Γ x <;> rfl
    | move x =>
      simp only [knownFieldsW, knownFields, knownFieldsAtom, Checker.outcome, outcome_bind, alookupW_outcome]
      cases AList.lookup Γ x <;> rfl
    | _ => rfl
  | add l r => rfl
  | mk s fs => exact mapKnownW_outcome Γ fs

theorem bindPatW_outcome (d : StructDecl) (K : List (Name × Option Scalar)) (pat : List (Name × Binder)) :
    ∀ Γ, (bindPatW (R := R) d K pat Γ).outcome = .ok (bindPat d K pat Γ) := by
  induction pat with
  | nil => intro; rfl
  | cons head rest ih =>
    intro Γ
    obtain ⟨f, b⟩ := head
    cases b with
    | wild => exact ih Γ
    | name x =>
      simp only [bindPatW, bindPat, Checker.outcome, outcome_bind, alookupW_outcome]
      cases AList.lookup d.fields f with
      | none => exact ih Γ
      | some st => simp only [outcome_bind, alookupW_outcome]; exact ih _

theorem checkStmtWithW_outcome (policy : ArithmeticPolicy) (Δ : Decls) (Γ : Ctx) (s : Stmt) :
    (checkStmtWithW policy Δ Γ s).outcome = verdictOf (checkStmtWith policy.permits Δ Γ s) := by
  cases s with
  | let_ b t e =>
    cases b with
    | name x =>
      simp only [checkStmtWithW, checkStmtWith, Checker.outcome, outcome_bind, alookupW_outcome]
      cases hx : AList.lookup Γ x with
      | some _ =>
        have : ¬ Fresh Γ x := by simp [Fresh, hx]
        simp [this, verdictOf, refuse, Checker.outcome]
      | none =>
        have : Fresh Γ x := hx
        simp only [this, ↓reduceIte, outcome_bind, checkStmtExprWithW_outcome, bind, Except.bind]
        cases checkStmtExprWith policy.permits Δ Γ t e with
        | error r => rfl
        | ok next =>
          simp [verdictOf, knownExprW_outcome, knownFieldsW_outcome, Checker.outcome]
            
    | wild =>
      simp only [checkStmtWithW, checkStmtWith, Checker.outcome, outcome_bind,
        checkStmtExprWithW_outcome, bind, Except.bind]
      cases checkStmtExprWith policy.permits Δ Γ t e with
      | error r => rfl
      | ok next =>
        simp only [verdictOf, isCopyW_outcome]
        cases t.isCopy Δ <;> simp [refuse, Checker.outcome]
  | letStruct s pat e =>
    simp only [checkStmtWithW, checkStmtWith, Checker.outcome, outcome_bind,
      checkStmtExprWithW_outcome, bind, Except.bind]
    cases checkStmtExprWith policy.permits Δ Γ (.struct s) e with
    | error r => rfl
    | ok next =>
      simp only [verdictOf, findDeclW_outcome]
      cases findDecl Δ s with
      | none => rfl
      | some d =>
        simp only [outcome_bind, checkPatternW_outcome]
        cases checkPattern d pat with
        | error r => rfl
        | ok u =>
          simp only [verdictOf, checkPatternBindersW_outcome]
          cases checkPatternBinders next pat with
          | error r => rfl
          | ok u =>
            simp [knownFieldsW_outcome, bindPatW_outcome]

theorem finishChecksW_outcome (Δ : Decls) (atReturn : Bool) (Γ : Ctx) :
    (finishChecksW Δ atReturn Γ).outcome = verdictOf (finishChecks Δ atReturn Γ) := by
  induction Γ with
  | nil => rfl
  | cons head rest ih =>
    obtain ⟨x, entry⟩ := head
    simp only [finishChecksW, finishChecks, Checker.outcome, outcome_bind, isCopyW_outcome]
    by_cases h1 : (atReturn && !entry.ty.isCopy Δ && entry.live) = true
    · simp [h1, verdictOf, refuse, Checker.outcome]
    · by_cases h2 : entry.used = true
      · simp only [h1, Bool.false_eq_true, ↓reduceIte, h2]; exact ih
      · simp [h1, h2, verdictOf, refuse, Checker.outcome]

theorem checkEndW_outcome (Δ : Decls) (Γ : Ctx) (ending : Terminator) :
    (checkEndW Δ Γ ending).outcome = verdictOf (checkEnd Δ Γ ending) := by
  cases ending with
  | abort site => exact finishChecksW_outcome Δ false Γ
  | ret r =>
    simp only [checkEndW, checkEnd, Checker.outcome, outcome_bind, chargeRows_outcome,
      requireExprTypeW_outcome, bind, Except.bind]
    cases requireExprType Δ Γ.tys (.scalar (.int .u8)) (.atom r) with
    | error e => rfl
    | ok u =>
      simp only [verdictOf, useAtomW_outcome]
      cases useAtom Δ Γ r with
      | error e => rfl
      | ok next => exact finishChecksW_outcome Δ true next

theorem checkCoreBodyWithW_outcome (policy : ArithmeticPolicy) (Δ : Decls) (ending : Terminator)
    (ss : List Stmt) : ∀ Γ position,
      (checkCoreBodyWithW policy Δ Γ position ss ending).outcome =
        verdictOf (checkCoreBodyWith policy Δ Γ position ss ending) := by
  induction ss with
  | nil =>
    intro Γ position
    simp only [checkCoreBodyWithW, checkCoreBodyWith, Checker.outcome, outcome_bind, mapReject_outcome,
      checkEndW_outcome]
    cases checkEnd Δ Γ ending <;> rfl
  | cons s ss ih =>
    intro Γ position
    simp only [checkCoreBodyWithW, checkCoreBodyWith, Checker.outcome, outcome_bind, mapReject_outcome,
      checkStmtWithW_outcome]
    cases checkStmtWith policy.permits Δ Γ s with
    | error r => rfl
    | ok Γ₁ =>
      simp only [verdictOf, ih Γ₁ (position + 1)]
      cases checkCoreBodyWith policy Δ Γ₁ (position + 1) ss ending <;> rfl

theorem checkDeclsFromW_outcome (Δ : Decls) : ∀ seen index,
    (checkDeclsFromW seen index Δ).outcome = verdictOf (checkDeclsFrom seen index Δ) := by
  induction Δ with
  | nil => intro _ _; rfl
  | cons d rest ih =>
    intro seen index
    simp only [checkDeclsFromW, checkDeclsFrom, Checker.outcome, outcome_bind, memW_outcome]
    by_cases h1 : d.name ∈ seen
    · simp [h1, verdictOf, refuse, Checker.outcome]
    · by_cases h2 : d.name = ⟨"main"⟩
      · have h1' : (⟨"main"⟩ : Name) ∉ seen := h2 ▸ h1
        simp [h2, h1', verdictOf, refuse, Checker.outcome]
      · simp only [h1, decide_false, Bool.false_eq_true, ↓reduceIte, h2, outcome_bind,
          chargeRows_outcome, firstRepeatedW_outcome, bind, Except.bind]
        rw [rejectFoundW_outcome]
        cases rejectFound (firstRepeated? (d.fields.map Prod.fst)) (Refusal.duplicateDeclaredField index d.name) with
        | error r => rfl
        | ok u => exact ih _ _

/-- **The metered Core checker reaches `checkProgramWith`'s result**, the discharges or the
refusal. -/
theorem checkProgramWithW_outcome (policy : ArithmeticPolicy) (p : Program) :
    (checkProgramWithW policy p).outcome = verdictOf (checkProgramWith policy p) := by
  simp only [checkProgramWithW, checkProgramWith, outcome_bind, checkDeclsFromW_outcome, checkDecls]
  cases checkDeclsFrom [] 0 p.decls with
  | error r => rfl
  | ok u => exact checkCoreBodyWithW_outcome policy p.decls p.ending p.body [] 0

end Outcome

/-! ## Context growth of the unmetered checker

The scans the checker makes over its context are bounded by the context's length and its entries'
field facts. These follow from the checker's own results. -/

section Growth

/-- Every entry's field facts have at most `B` rows. -/
def FactsWithin (B : Nat) (Γ : Ctx) : Prop := ∀ p ∈ Γ, p.2.kfields.length ≤ B

theorem verdictOf_eq_ok {r : Except R α} {v : α} (h : verdictOf r = .ok v) : r = .ok v := by
  cases r <;> simp_all [verdictOf]

private theorem update_length (Γ : Ctx) (x : Var) (f : Entry → Entry) :
    (AList.update Γ x f).length = Γ.length := by
  induction Γ with
  | nil => rfl
  | cons head rest ih =>
    obtain ⟨k, a⟩ := head
    by_cases h : k = x <;> simp [AList.update, h, ih]

private theorem update_facts {B : Nat} (Γ : Ctx) (x : Var) (moved : Bool) (hΓ : FactsWithin B Γ) :
    FactsWithin B (AList.update Γ x (Entry.read moved)) := by
  induction Γ with
  | nil => intro p hp; cases hp
  | cons head rest ih =>
    obtain ⟨k, a⟩ := head
    have hrest : FactsWithin B rest := fun p hp => hΓ p (List.mem_cons_of_mem _ hp)
    have hhead : a.kfields.length ≤ B := hΓ (k, a) (List.mem_cons_self ..)
    intro p hp
    by_cases h : k = x
    · simp only [AList.update, h, ↓reduceIte, List.mem_cons] at hp
      rcases hp with rfl | hp
      · exact hhead
      · exact hrest p hp
    · simp only [AList.update, h, ↓reduceIte, List.mem_cons] at hp
      rcases hp with rfl | hp
      · exact hhead
      · exact ih hrest p hp

theorem useAtom_growth {B : Nat} {Δ : Decls} {Γ Γ' : Ctx} {a : Atom} (h : useAtom Δ Γ a = .ok Γ')
    (hΓ : FactsWithin B Γ) : Γ'.length = Γ.length ∧ FactsWithin B Γ' := by
  cases a with
  | int t n => cases h; exact ⟨rfl, hΓ⟩
  | bool b => cases h; exact ⟨rfl, hΓ⟩
  | copy x =>
    simp only [useAtom] at h
    split at h
    · split at h
      · split at h
        · cases h; exact ⟨update_length _ _ _, update_facts _ _ _ hΓ⟩
        · cases h
      · cases h
    · cases h
  | move x =>
    simp only [useAtom] at h
    split at h
    · split at h
      · split at h
        · cases h
        · cases h; exact ⟨update_length _ _ _, update_facts _ _ _ hΓ⟩
      · cases h
    · cases h

theorem readAtoms_growth {B : Nat} {Δ : Decls} (atoms : List Atom) :
    ∀ {Γ Γ' : Ctx}, readAtoms Δ Γ atoms = .ok Γ' → FactsWithin B Γ →
      Γ'.length = Γ.length ∧ FactsWithin B Γ' := by
  induction atoms with
  | nil => intro Γ Γ' h hΓ; cases h; exact ⟨rfl, hΓ⟩
  | cons a as ih =>
    intro Γ Γ' h hΓ
    simp only [readAtoms] at h
    split at h
    · rename_i Γ₁ hu
      obtain ⟨hl, hf⟩ := useAtom_growth hu hΓ
      obtain ⟨hl', hf'⟩ := ih h hf
      exact ⟨hl'.trans hl, hf'⟩
    · cases h

theorem checkStmtExprWith_growth {B : Nat} {evidence : Ctx → Expr → Bool} {Δ : Decls} {Γ Γ' : Ctx}
    {t : Ty} {e : Expr} (h : checkStmtExprWith evidence Δ Γ t e = .ok Γ') (hΓ : FactsWithin B Γ) :
    Γ'.length = Γ.length ∧ FactsWithin B Γ' := by
  simp only [checkStmtExprWith, bind, Except.bind] at h
  split at h
  · cases h
  · split at h
    · cases h
    · rename_i next hr
      split at h
      · cases h; exact readAtoms_growth _ hr hΓ
      · cases h

/-- The rows of an expression's field facts: a struct literal's fields, a read's recorded facts. -/
theorem knownFields_length {B : Nat} {Γ : Ctx} (hΓ : FactsWithin B Γ) (e : Expr) :
    (knownFields Γ e).length ≤ B ∨ ∃ s fs, e = .mk s fs ∧ (knownFields Γ e).length = fs.length := by
  cases e with
  | atom a =>
    left
    cases a with
    | copy x | move x =>
      simp only [knownFields, knownFieldsAtom]
      cases hx : AList.lookup Γ x with
      | none => simp
      | some entry => exact hΓ (x, entry) (AList.lookup_mem hx)
    | _ => simp [knownFields, knownFieldsAtom]
  | add l r => left; simp [knownFields]
  | mk s fs => right; exact ⟨s, fs, rfl, by simp [knownFields, AList.map]⟩

/-- The locals a statement can add to the context. -/
def stmtGrowth : Stmt → Nat
  | .let_ (.name _) _ _ => 1
  | .let_ .wild _ _ => 0
  | .letStruct _ pat _ => pat.length

private theorem bindPat_growth {B : Nat} (d : StructDecl) (K : List (Name × Option Scalar))
    (pat : List (Name × Binder)) : ∀ Γ, FactsWithin B Γ →
      (bindPat d K pat Γ).length ≤ Γ.length + pat.length ∧ FactsWithin B (bindPat d K pat Γ) := by
  induction pat with
  | nil => intro Γ hΓ; exact ⟨by simp [bindPat], hΓ⟩
  | cons head rest ih =>
    intro Γ hΓ
    obtain ⟨f, b⟩ := head
    cases b with
    | wild =>
      obtain ⟨hl, hf⟩ := ih Γ hΓ
      exact ⟨by simp only [bindPat, List.length_cons]; omega, hf⟩
    | name x =>
      simp only [bindPat]
      split
      · rename_i st _
        generalize he :
          ({ ty := .scalar st, live := true, used := false, known := fieldFact K f } : Entry) = entry
        have hΓ' : FactsWithin B ((x, entry) :: Γ) := by
          intro p hp
          rcases List.mem_cons.mp hp with rfl | hp
          · simp [← he]
          · exact hΓ p hp
        obtain ⟨hl, hf⟩ := ih _ hΓ'
        exact ⟨by simp only [List.length_cons] at hl ⊢; omega, hf⟩
      · obtain ⟨hl, hf⟩ := ih Γ hΓ
        exact ⟨by simp only [List.length_cons]; omega, hf⟩

/-- An admitted statement adds at most `stmtGrowth` locals; their field facts are a read's
recorded facts or a struct literal's fields. -/
theorem checkStmtWith_growth {B : Nat} {evidence : Ctx → Expr → Bool} {Δ : Decls} {Γ Γ' : Ctx}
    {s : Stmt} (h : checkStmtWith evidence Δ Γ s = .ok Γ') (hΓ : FactsWithin B Γ)
    (hfields : ∀ name fs, (∃ b t, s = .let_ b t (.mk name fs)) ∨ (∃ n pat, s = .letStruct n pat (.mk name fs)) →
      fs.length ≤ B) :
    Γ'.length ≤ Γ.length + stmtGrowth s ∧ FactsWithin B Γ' := by
  cases s with
  | let_ b t e =>
    cases b with
    | name x =>
      simp only [checkStmtWith, bind, Except.bind] at h
      split at h
      · split at h
        · cases h
        · rename_i next hn
          cases h
          obtain ⟨hl, hf⟩ := checkStmtExprWith_growth hn hΓ
          refine ⟨by simp [stmtGrowth, hl], ?_⟩
          intro p hp
          rcases List.mem_cons.mp hp with rfl | hp
          · rcases knownFields_length hΓ e with hk | ⟨n, fs, rfl, hk⟩
            · exact hk
            · simp only at hk ⊢; rw [hk]; exact hfields n fs (.inl ⟨_, _, rfl⟩)
          · exact hf p hp
      · cases h
    | wild =>
      simp only [checkStmtWith, bind, Except.bind] at h
      split at h
      · cases h
      · rename_i next hn
        split at h
        · cases h
          obtain ⟨hl, hf⟩ := checkStmtExprWith_growth hn hΓ
          exact ⟨by simp [stmtGrowth, hl], hf⟩
        · cases h
  | letStruct n pat e =>
    simp only [checkStmtWith, bind, Except.bind] at h
    split at h
    · cases h
    · rename_i next hn
      obtain ⟨hl, hf⟩ := checkStmtExprWith_growth hn hΓ
      cases hd : findDecl Δ n with
      | none => simp [hd] at h
      | some d =>
        simp only [hd] at h
        cases hp : checkPattern d pat with
        | error r => simp [hp] at h
        | ok u =>
          cases hb : checkPatternBinders next pat with
          | error r => simp [hp, hb] at h
          | ok u' =>
            simp only [hp, hb, Except.ok.injEq] at h
            subst h
            obtain ⟨hl', hf'⟩ := bindPat_growth (B := B) d (knownFields Γ e) pat next hf
            exact ⟨by simp only [stmtGrowth]; omega, hf'⟩

end Growth

/-! ## Cost

Every scan is bounded by a width `W`: the context, the declarations, a declaration's fields and a
statement's own lists each have at most `W - 2` rows. Each function's work is a linear count of its
own written rows, times `W`. -/

section Cost
open Checker (cost_bind_le)

theorem cost_refuse (r : R) : (refuse (α := α) r).cost = 0 := rfl

private theorem scan_le {n m W : Nat} (h : m + 2 ≤ W) : (n + 1) * (m + 2) ≤ n * W + W := by
  have := Nat.mul_le_mul_left (n + 1) h
  rwa [Nat.add_mul n 1 W, Nat.one_mul] at this

private theorem ctx_tys_length (Γ : Ctx) : Γ.tys.length = Γ.length := by
  simp [Ctx.tys, AList.map]

theorem alookupW_cost_le [DecidableEq κ] {l : AList κ α} {W : Nat} (k : κ) (h : l.length + 2 ≤ W) :
    (alookupW (R := R) l k).cost + 1 ≤ W := by
  have := alookupW_cost (R := R) l k; omega

theorem inferAtomTypeW_cost (Γ : TyCtx) (a : Atom) {W : Nat} (hΓ : Γ.length + 2 ≤ W) :
    (inferAtomTypeW Γ a).cost ≤ W := by
  cases a with
  | int t n =>
    simp only [inferAtomTypeW, Checker.cost]
    split <;> simp [Checker.cost, cost_refuse] <;> omega
  | bool b => simp [inferAtomTypeW, Checker.cost]; omega
  | copy x | move x =>
    simp only [inferAtomTypeW, Checker.cost]
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _) (rest := 0) fun v _ => ?_))
      (alookupW_cost_le x hΓ)
    cases v <;> simp [Checker.cost, cost_refuse]

theorem inferAddOperandW_cost (Γ : TyCtx) (a : Atom) {W : Nat} (hΓ : Γ.length + 2 ≤ W) :
    (inferAddOperandW Γ a).cost ≤ W := by
  unfold inferAddOperandW
  refine Nat.le_trans (cost_bind_le (Nat.le_of_eq (mapReject_cost _ _)) (rest := 0) fun v _ => ?_)
    (by simpa using inferAtomTypeW_cost Γ a hΓ)
  split <;> simp [Checker.cost, cost_refuse]

theorem checkFieldTypesW_cost (Γ : TyCtx) (d : StructDecl) (fs : List (Name × Atom)) {W : Nat}
    (hΓ : Γ.length + 2 ≤ W) (hd : d.fields.length + 2 ≤ W) :
    (checkFieldTypesW Γ d fs).cost ≤ 3 * (fs.length * W) + W := by
  induction fs with
  | nil => simp [checkFieldTypesW, Checker.cost]; omega
  | cons head rest ih =>
    obtain ⟨field, atom⟩ := head
    simp only [checkFieldTypesW, Checker.cost, List.length_cons]
    rw [Nat.add_mul rest.length 1 W, Nat.one_mul]
    have hl := alookupW_cost_le (R := Reason) field hd
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _)
      (rest := W + (3 * (rest.length * W) + W)) fun v _ => ?_)) (by omega)
    cases v with
    | none => simp [cost_refuse]
    | some expected =>
      refine cost_bind_le (Nat.le_trans (Nat.le_of_eq (mapReject_cost _ _)) (inferAtomTypeW_cost Γ atom hΓ))
        fun actual _ => ?_
      split
      · exact ih
      · simp [cost_refuse]

theorem rejectFoundW_cost {ε : Type} (found : Option α) (reason : α → ε) :
    (rejectFoundW found reason).cost = 0 := by
  cases found <;> rfl

theorem firstRepeatedW_cost_le [DecidableEq α] (xs : List α) {W : Nat} (h : xs.length + 2 ≤ W) :
    (firstRepeatedW (R := R) xs []).cost ≤ xs.length * W + W := by
  have := firstRepeatedW_cost (R := R) xs []
  simp only [List.length_nil, Nat.add_zero] at this
  exact Nat.le_trans this (scan_le h)

private theorem scan_le' {n m W : Nat} (h : n + 1 ≤ W) : (n + 1) * (m + 2) ≤ m * W + 2 * W := by
  have := Nat.mul_le_mul_right (m + 2) h
  rw [Nat.mul_comm W, Nat.add_mul m 2 W] at this
  exact this

/-- A search whose test looks up a table: one lookup per searched row. -/
theorem findLookupW_cost [DecidableEq κ] (l : List α) (key : α → κ) (table : AList κ β) (out : Option β → Bool) :
    (findMW (fun q => (alookupW (R := R) table (key q)).bind fun v => .pure (out v)) l).cost ≤
      (l.length + 1) * (table.length + 2) := by
  refine findMW_cost _ (c := table.length + 1) (fun q => ?_) l
  have := cost_bind_le (alookupW_cost (R := R) table (key q))
    (next := fun v => (.pure (out v) : Work R Bool)) (rest := 0) fun _ _ => Nat.le_refl 0
  omega

theorem checkFieldsW_cost (Γ : TyCtx) (d : StructDecl) (fs : List (Name × Atom)) {W : Nat}
    (hΓ : Γ.length + 2 ≤ W) (hd : d.fields.length + 2 ≤ W) (hfs : fs.length + 2 ≤ W) :
    (checkFieldsW Γ d fs).cost ≤ 5 * (fs.length * W) + 5 * W := by
  unfold checkFieldsW
  have hcharge := chargeRows_cost (R := Reason) fs
  have hrep := firstRepeatedW_cost_le (R := Reason) (fs.map Prod.fst) (W := W) (by simpa using hfs)
  rw [List.length_map] at hrep
  have htypes := checkFieldTypesW_cost Γ d fs hΓ hd
  have hmiss := Nat.le_trans (findLookupW_cost (R := Reason) d.fields Prod.fst fs Option.isNone)
    (scan_le' (m := fs.length) (show d.fields.length + 1 ≤ W by omega))
  refine Nat.le_trans (cost_bind_le (Nat.le_of_eq hcharge)
    (rest := (fs.length * W + W) + (0 + ((3 * (fs.length * W) + W) + ((fs.length * W + 2 * W) + 0))))
    fun _ _ => ?_) (by omega)
  refine cost_bind_le hrep fun found _ => ?_
  refine cost_bind_le (Nat.le_of_eq (rejectFoundW_cost found _)) fun _ _ => ?_
  refine cost_bind_le htypes fun _ _ => ?_
  refine cost_bind_le hmiss fun missing _ => ?_
  exact Nat.le_of_eq (rejectFoundW_cost missing _)

/-- The declarations fit the width: their list and each one's fields. -/
structure DeclsFit (W : Nat) (Δ : Decls) : Prop where
  decls : Δ.length + 2 ≤ W
  fields : ∀ d ∈ Δ, d.fields.length + 2 ≤ W

theorem findDeclW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (s : Name) :
    (findDeclW (R := R) Δ s).cost + 1 ≤ W := by
  have := findW_cost (R := R) (fun d => d.name == s) Δ
  have := hΔ.decls
  unfold findDeclW; omega

theorem findDecl_mem {Δ : Decls} {s : Name} {d : StructDecl} (h : findDecl Δ s = some d) : d ∈ Δ :=
  List.mem_of_find?_eq_some h

/-- An expression's checking work, in units of the width. -/
def exprWork : Expr → Nat
  | .atom _ => 2
  | .add _ _ => 3
  | .mk _ fs => 5 * fs.length + 7

theorem inferExprTypeW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (Γ : TyCtx) (e : Expr)
    (hΓ : Γ.length + 2 ≤ W) (he : e.atoms.length + 2 ≤ W) :
    (inferExprTypeW Δ Γ e).cost ≤ exprWork e * W := by
  cases e with
  | atom a =>
    simp only [inferExprTypeW, Checker.cost, mapReject_cost, exprWork]
    have := inferAtomTypeW_cost Γ a hΓ
    omega
  | add l r =>
    simp only [inferExprTypeW, Checker.cost, exprWork]
    have hl := inferAddOperandW_cost Γ l hΓ
    have hr := inferAddOperandW_cost Γ r hΓ
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le hl (rest := W + 0) fun lt _ => ?_)) (by omega)
    refine cost_bind_le hr fun rt _ => ?_
    split <;> simp [Checker.cost, cost_refuse]
  | mk s fs =>
    simp only [Expr.atoms, List.length_map] at he
    simp only [inferExprTypeW, Checker.cost, exprWork]
    rw [Nat.add_mul, Nat.mul_assoc]
    have hd := findDeclW_cost (R := Reason) hΔ s
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _)
      (rest := 5 * (fs.length * W) + 5 * W) fun found hfound => ?_)) (by omega)
    cases found with
    | none => simp [cost_refuse]
    | some d =>
      rw [findDeclW_outcome] at hfound
      have hdf := hΔ.fields d (findDecl_mem (by injection hfound))
      refine Nat.le_trans (cost_bind_le (checkFieldsW_cost Γ d fs hΓ hdf he) (rest := 0)
        fun _ _ => Nat.le_refl 0) (by omega)

theorem requireExprTypeW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (Γ : TyCtx) (t : Ty) (e : Expr)
    (hΓ : Γ.length + 2 ≤ W) (he : e.atoms.length + 2 ≤ W) :
    (requireExprTypeW Δ Γ t e).cost ≤ exprWork e * W := by
  unfold requireExprTypeW
  refine Nat.le_trans (cost_bind_le (inferExprTypeW_cost hΔ Γ e hΓ he) (rest := 0) fun _ _ => ?_)
    (by omega)
  split <;> simp [Checker.cost, cost_refuse]

theorem isCopyW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (t : Ty) :
    (isCopyW (R := R) Δ t).cost ≤ W := by
  cases t with
  | scalar _ => have := hΔ.decls; simp [isCopyW, Checker.cost]; omega
  | struct s =>
    simp only [isCopyW, Checker.cost]
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _) (rest := 0) fun v _ => ?_))
      (findDeclW_cost hΔ s)
    cases v <;> simp [Checker.cost]

theorem useAtomW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (Γ : Ctx) (a : Atom)
    (hΓ : Γ.length + 2 ≤ W) : (useAtomW Δ Γ a).cost ≤ 3 * W := by
  have hc := isCopyW_cost (R := Reason) hΔ
  have hu := fun (x : Var) (f : Entry → Entry) => aupdateW_cost (R := Reason) Γ x f
  cases a with
  | int t n => simp [useAtomW, Checker.cost]; omega
  | bool b => simp [useAtomW, Checker.cost]; omega
  | copy x | move x =>
    simp only [useAtomW, Checker.cost]
    have hl := alookupW_cost_le (R := Reason) x hΓ
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _) (rest := W + W) fun v _ => ?_))
      (by omega)
    cases v with
    | none => simp [cost_refuse]
    | some e =>
      simp only
      split
      · refine Nat.le_trans (cost_bind_le (hc e.ty) (rest := W) fun copy _ => ?_) (Nat.le_refl _)
        split
        · have := hu x (Entry.read false); simp [cost_refuse] <;> omega
        · have := hu x (Entry.read true); simp [cost_refuse] <;> omega
      · simp [cost_refuse]

theorem useAtom_length {Δ : Decls} {Γ Γ' : Ctx} {a : Atom} (h : useAtom Δ Γ a = .ok Γ') :
    Γ'.length = Γ.length := by
  cases a with
  | int t n => cases h; rfl
  | bool b => cases h; rfl
  | copy x | move x =>
    simp only [useAtom] at h
    split at h
    · split at h
      · split at h <;> cases h <;> exact update_length _ _ _
      · cases h
    · cases h

theorem readAtomsW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (atoms : List Atom) :
    ∀ Γ : Ctx, Γ.length + 2 ≤ W → (readAtomsW Δ Γ atoms).cost ≤ 4 * (atoms.length * W) + W := by
  induction atoms with
  | nil => intro Γ hΓ; simp [readAtomsW, Checker.cost]; omega
  | cons a as ih =>
    intro Γ hΓ
    simp only [readAtomsW, Checker.cost, List.length_cons]
    rw [Nat.add_mul as.length 1 W, Nat.one_mul]
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (useAtomW_cost hΔ Γ a hΓ)
      (rest := 4 * (as.length * W) + W) fun Γ₁ h₁ => ?_)) (by omega)
    rw [useAtomW_outcome] at h₁
    exact ih Γ₁ (by rw [useAtom_length (verdictOf_eq_ok h₁)]; exact hΓ)

theorem atomBoundsW_cost (Γ : Ctx) (a : Atom) {W : Nat} (hΓ : Γ.length + 2 ≤ W) :
    (atomBoundsW (R := R) Γ a).cost ≤ W := by
  cases a with
  | copy x =>
    simp only [atomBoundsW, Checker.cost]
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _) (rest := 0) fun v _ => ?_))
      (alookupW_cost_le x hΓ)
    cases v <;> simp [Checker.cost]
  | _ => simp [atomBoundsW, Checker.cost]; omega

theorem evidenceW_cost (policy : ArithmeticPolicy) (Γ : Ctx) (e : Expr) {W : Nat}
    (hΓ : Γ.length + 2 ≤ W) : (evidenceW (R := R) policy Γ e).cost ≤ 3 * W := by
  cases policy with
  | runtime => simp [evidenceW, Checker.cost]; omega
  | static =>
    cases e with
    | add l r =>
      simp only [evidenceW, Checker.cost]
      refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (atomBoundsW_cost Γ l hΓ) (rest := W + 0)
        fun _ _ => cost_bind_le (atomBoundsW_cost Γ r hΓ) fun _ _ => Nat.le_refl _)) (by omega)
    | _ => simp [evidenceW, Checker.cost]; omega

/-- A statement expression's work: its type, its reads and its evidence. -/
def stmtExprWork (e : Expr) : Nat := exprWork e + 4 * e.atoms.length + 6

theorem checkStmtExprWithW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (policy : ArithmeticPolicy)
    (Γ : Ctx) (t : Ty) (e : Expr) (hΓ : Γ.length + 2 ≤ W) (he : e.atoms.length + 2 ≤ W) :
    (checkStmtExprWithW policy Δ Γ t e).cost ≤ stmtExprWork e * W := by
  unfold checkStmtExprWithW stmtExprWork
  rw [Nat.add_mul, Nat.add_mul, Nat.mul_assoc]
  have hreq := requireExprTypeW_cost hΔ Γ.tys t e (by rw [ctx_tys_length]; exact hΓ) he
  refine Nat.le_trans (cost_bind_le (Nat.le_of_eq (chargeRows_cost Γ))
    (rest := exprWork e * W + (W + ((4 * (e.atoms.length * W) + W) + (3 * W + 0)))) fun _ _ => ?_)
    (by omega)
  refine cost_bind_le hreq fun _ _ => ?_
  refine cost_bind_le (Nat.le_trans (Nat.le_of_eq (chargeRows_cost e.atoms)) (by omega)) fun _ _ => ?_
  refine cost_bind_le (readAtomsW_cost hΔ e.atoms Γ hΓ) fun _ _ => ?_
  refine cost_bind_le (evidenceW_cost policy Γ e hΓ) fun ok _ => ?_
  split <;> simp [Checker.cost, cost_refuse]

theorem knownAtomW_cost (Γ : Ctx) (a : Atom) {W : Nat} (hΓ : Γ.length + 2 ≤ W) :
    (knownAtomW (R := R) Γ a).cost ≤ W := by
  cases a with
  | copy x =>
    simp only [knownAtomW, Checker.cost]
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _) (rest := 0)
      fun _ _ => Nat.le_refl 0)) (alookupW_cost_le x hΓ)
  | _ => simp [knownAtomW, Checker.cost]; omega

theorem knownExprW_cost (Γ : Ctx) (e : Expr) {W : Nat} (hΓ : Γ.length + 2 ≤ W) :
    (knownExprW (R := R) Γ e).cost ≤ 2 * W := by
  cases e with
  | atom a => have := knownAtomW_cost (R := R) Γ a hΓ; simp only [knownExprW]; omega
  | add l r =>
    simp only [knownExprW]
    refine Nat.le_trans (cost_bind_le (knownAtomW_cost Γ l hΓ) (rest := W + 0) fun _ _ =>
      cost_bind_le (knownAtomW_cost Γ r hΓ) fun _ _ => Nat.le_refl _) (by omega)
  | mk s fs => simp [knownExprW, Checker.cost]; omega

theorem mapKnownW_cost (Γ : Ctx) (fs : List (Name × Atom)) {W : Nat} (hΓ : Γ.length + 2 ≤ W) :
    (knownFieldsW.mapKnownW (R := R) Γ fs).cost ≤ fs.length * W := by
  induction fs with
  | nil => simp [knownFieldsW.mapKnownW, Checker.cost]
  | cons head rest ih =>
    obtain ⟨f, a⟩ := head
    simp only [knownFieldsW.mapKnownW, List.length_cons]
    rw [Nat.add_mul rest.length 1 W, Nat.one_mul, Nat.add_comm]
    exact cost_bind_le (knownAtomW_cost Γ a hΓ) fun _ _ =>
      Nat.le_trans (cost_bind_le ih (rest := 0) fun _ _ => Nat.le_refl 0) (Nat.le_refl _)

theorem knownFieldsW_cost (Γ : Ctx) (e : Expr) {W : Nat} (hΓ : Γ.length + 2 ≤ W) :
    (knownFieldsW (R := R) Γ e).cost ≤ e.atoms.length * W + W := by
  cases e with
  | atom a =>
    cases a with
    | copy x | move x =>
      simp only [knownFieldsW, Checker.cost]
      refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _) (rest := 0) fun v _ => ?_))
        (Nat.le_trans (alookupW_cost_le x hΓ) (Nat.le_add_left _ _))
      cases v <;> simp [Checker.cost]
    | _ => simp [knownFieldsW, Checker.cost]; omega
  | add l r => simp [knownFieldsW, Checker.cost]; omega
  | mk s fs =>
    simp only [knownFieldsW, Checker.cost, Expr.atoms, List.length_map]
    have := mapKnownW_cost (R := R) Γ fs hΓ
    omega

theorem checkPatternW_cost (d : StructDecl) (pat : List (Name × Binder)) {W : Nat}
    (hd : d.fields.length + 2 ≤ W) (hp : pat.length + 2 ≤ W) :
    (checkPatternW d pat).cost ≤ 3 * (pat.length * W) + 5 * W := by
  unfold checkPatternW
  have hrep := firstRepeatedW_cost_le (R := Reason) (pat.map Prod.fst) (W := W) (by simpa using hp)
  rw [List.length_map] at hrep
  have hunknown := Nat.le_trans (findLookupW_cost (R := Reason) pat Prod.fst d.fields Option.isNone)
    (scan_le hd)
  have hmissing := Nat.le_trans (findLookupW_cost (R := Reason) d.fields Prod.fst pat Option.isNone)
    (scan_le' (m := pat.length) (show d.fields.length + 1 ≤ W by omega))
  refine Nat.le_trans (cost_bind_le (Nat.le_of_eq (chargeRows_cost pat))
    (rest := (pat.length * W + W) + (0 + ((pat.length * W + W) + (0 + ((pat.length * W + 2 * W) + 0)))))
    fun _ _ => ?_) (by omega)
  refine cost_bind_le hrep fun found _ => ?_
  refine cost_bind_le (Nat.le_of_eq (rejectFoundW_cost found _)) fun _ _ => ?_
  refine cost_bind_le hunknown fun unknown _ => ?_
  refine cost_bind_le (Nat.le_of_eq (rejectFoundW_cost unknown _)) fun _ _ => ?_
  exact cost_bind_le hmissing fun missing _ => Nat.le_of_eq (rejectFoundW_cost missing _)

theorem patNames_length (pat : List (Name × Binder)) : (patNames pat).length ≤ pat.length := by
  induction pat with
  | nil => simp [patNames]
  | cons head rest ih =>
    obtain ⟨f, b⟩ := head
    cases b <;> simp [patNames] <;> omega

theorem checkPatternBindersW_cost (Γ : Ctx) (pat : List (Name × Binder)) {W : Nat}
    (hΓ : Γ.length + 2 ≤ W) (hp : pat.length + 2 ≤ W) :
    (checkPatternBindersW Γ pat).cost ≤ 2 * (pat.length * W) + 3 * W := by
  unfold checkPatternBindersW
  have hn := patNames_length pat
  have hnW := Nat.mul_le_mul_right W hn
  have hrep := firstRepeatedW_cost_le (R := Reason) (patNames pat) (W := W) (by omega)
  have hbound := Nat.le_trans
    (findLookupW_cost (R := Reason) (patNames pat) id Γ Option.isSome) (scan_le hΓ)
  refine Nat.le_trans (cost_bind_le (Nat.le_of_eq (chargeRows_cost pat))
    (rest := (pat.length * W + W) + (0 + ((pat.length * W + W) + 0))) fun _ _ => ?_) (by omega)
  refine cost_bind_le (Nat.le_trans hrep (by omega)) fun found _ => ?_
  refine cost_bind_le (Nat.le_of_eq (rejectFoundW_cost found _)) fun _ _ => ?_
  refine cost_bind_le (Nat.le_trans hbound (by omega)) fun bound _ => ?_
  exact Nat.le_of_eq (rejectFoundW_cost bound _)

theorem bindPatW_cost (d : StructDecl) (K : List (Name × Option Scalar)) {W : Nat}
    (hd : d.fields.length + 2 ≤ W) (hK : K.length ≤ W) (pat : List (Name × Binder)) :
    ∀ Γ, (bindPatW (R := R) d K pat Γ).cost ≤ 3 * (pat.length * W) + W := by
  induction pat with
  | nil => intro Γ; simp [bindPatW, Checker.cost]; omega
  | cons head rest ih =>
    intro Γ
    obtain ⟨f, b⟩ := head
    simp only [List.length_cons]
    rw [Nat.add_mul rest.length 1 W, Nat.one_mul]
    cases b with
    | wild => simp only [bindPatW, Checker.cost]; have := ih Γ; omega
    | name x =>
      simp only [bindPatW, Checker.cost]
      have hl := alookupW_cost_le (R := R) f hd
      have hk := alookupW_cost (R := R) K f
      refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _)
        (rest := (K.length + 1) + (3 * (rest.length * W) + W)) fun v _ => ?_)) (by omega)
      cases v with
      | none => exact Nat.le_trans (ih Γ) (by omega)
      | some st => exact cost_bind_le hk fun _ _ => ih _

/-- The rows a statement writes: its expression's atoms and its pattern. -/
def stmtRows : Stmt → Nat
  | .let_ _ _ e => e.atoms.length
  | .letStruct _ pat e => e.atoms.length + pat.length

/-- A statement's checking work, in units of the width. -/
def stmtWork : Stmt → Nat
  | .let_ _ _ e => stmtExprWork e + e.atoms.length + 4
  | .letStruct _ pat e => stmtExprWork e + e.atoms.length + 8 * pat.length + 11

theorem checkStmtWithW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (policy : ArithmeticPolicy)
    (Γ : Ctx) (s : Stmt) (hΓ : Γ.length + 2 ≤ W) (hF : FactsWithin W Γ) (hs : stmtRows s + 2 ≤ W) :
    (checkStmtWithW policy Δ Γ s).cost ≤ stmtWork s * W := by
  cases s with
  | let_ b t e =>
    simp only [stmtRows] at hs
    have hx := checkStmtExprWithW_cost hΔ policy Γ t e hΓ hs
    simp only [stmtWork, Nat.add_mul]
    cases b with
    | name x =>
      simp only [checkStmtWithW, Checker.cost]
      have hl := alookupW_cost_le (R := Reason) x hΓ
      refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_refl _)
        (rest := stmtExprWork e * W + (2 * W + (e.atoms.length * W + W + 0))) fun v _ => ?_))
        (by omega)
      cases v with
      | some _ => simp [cost_refuse]
      | none =>
        exact cost_bind_le hx fun _ _ => cost_bind_le (knownExprW_cost Γ e hΓ) fun _ _ =>
          cost_bind_le (knownFieldsW_cost Γ e hΓ) fun _ _ => Nat.le_refl _
    | wild =>
      simp only [checkStmtWithW, Checker.cost]
      refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le hx (rest := W + 0) fun _ _ =>
        cost_bind_le (isCopyW_cost hΔ t) fun copy _ => ?_)) (by omega)
      split <;> simp [Checker.cost, cost_refuse]
  | letStruct n pat e =>
    simp only [stmtRows] at hs
    have he : e.atoms.length + 2 ≤ W := by omega
    have hp : pat.length + 2 ≤ W := by omega
    have hx := checkStmtExprWithW_cost hΔ policy Γ (.struct n) e hΓ he
    simp only [stmtWork, Nat.add_mul, Nat.mul_assoc]
    simp only [checkStmtWithW, Checker.cost]
    have hd := findDeclW_cost (R := Reason) hΔ n
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le hx
      (rest := (W - 1) + ((3 * (pat.length * W) + 5 * W) + ((2 * (pat.length * W) + 3 * W) +
        ((e.atoms.length * W + W) + (3 * (pat.length * W) + W))))) fun next hnext => ?_)) (by omega)
    rw [checkStmtExprWithW_outcome] at hnext
    have hlen := (checkStmtExprWith_growth (verdictOf_eq_ok hnext) hF).1
    refine cost_bind_le (by omega) fun found hfound => ?_
    cases found with
    | none => simp [cost_refuse]
    | some d =>
      rw [findDeclW_outcome] at hfound
      have hdf := hΔ.fields d (findDecl_mem (by injection hfound))
      refine cost_bind_le (checkPatternW_cost d pat hdf hp) fun _ _ => ?_
      refine cost_bind_le (checkPatternBindersW_cost next pat (by omega) hp) fun _ _ => ?_
      refine cost_bind_le (knownFieldsW_cost Γ e hΓ) fun K hK => ?_
      rw [knownFieldsW_outcome] at hK
      have hKlen : K.length ≤ W := by
        injection hK with hK; subst hK
        rcases knownFields_length hF e with h | ⟨s', fs, rfl, h⟩
        · exact h
        · simp only [Expr.atoms, List.length_map] at he; omega
      exact bindPatW_cost d K hdf hKlen pat next

theorem finishChecksW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (atReturn : Bool) (Γ : Ctx) :
    (finishChecksW Δ atReturn Γ).cost ≤ 2 * (Γ.length * W) + W := by
  have hW := hΔ.decls
  induction Γ with
  | nil => simp [finishChecksW, Checker.cost]; omega
  | cons head rest ih =>
    obtain ⟨x, entry⟩ := head
    simp only [finishChecksW, Checker.cost, List.length_cons]
    rw [Nat.add_mul rest.length 1 W, Nat.one_mul]
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (isCopyW_cost hΔ entry.ty)
      (rest := 2 * (rest.length * W) + W) fun copy _ => ?_)) (by omega)
    split
    · simp [cost_refuse]
    · split
      · exact ih
      · simp [cost_refuse]

theorem checkEndW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (hW : 3 ≤ W) (Γ : Ctx)
    (ending : Terminator) (hΓ : Γ.length + 2 ≤ W) :
    (checkEndW Δ Γ ending).cost ≤ 2 * (Γ.length * W) + 8 * W := by
  cases ending with
  | abort site =>
    simp only [checkEndW, Checker.cost]
    have := finishChecksW_cost hΔ false Γ
    omega
  | ret r =>
    simp only [checkEndW, Checker.cost]
    have hreq := requireExprTypeW_cost hΔ Γ.tys (.scalar (.int .u8)) (.atom r)
      (by rw [ctx_tys_length]; exact hΓ) (by simp [Expr.atoms]; omega)
    simp only [exprWork] at hreq
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_of_eq (chargeRows_cost Γ))
      (rest := 2 * W + (3 * W + (2 * (Γ.length * W) + W))) fun _ _ => ?_)) (by omega)
    refine cost_bind_le hreq fun _ _ => ?_
    refine cost_bind_le (useAtomW_cost hΔ Γ r hΓ) fun next hnext => ?_
    rw [useAtomW_outcome] at hnext
    have := finishChecksW_cost hΔ true next
    rw [useAtom_length (verdictOf_eq_ok hnext)] at this
    exact this

theorem mapReject_outcome_ok {f : R → R'} {check : Work R α} {value : α}
    (h : (mapReject f check).outcome = .ok value) : check.outcome = .ok value := by
  rw [mapReject_outcome] at h
  split at h <;> first | (cases h; done) | (rename_i hv; injection h with h; subst h; exact hv)

/-- The locals a body can add. -/
def bodyGrowth : List Stmt → Nat
  | [] => 0
  | s :: ss => stmtGrowth s + bodyGrowth ss

/-- A body's statement work, in units of the width. -/
def bodyWork : List Stmt → Nat
  | [] => 0
  | s :: ss => stmtWork s + 1 + bodyWork ss

theorem checkCoreBodyWithW_cost {W : Nat} {Δ : Decls} (hΔ : DeclsFit W Δ) (hW : 3 ≤ W)
    (policy : ArithmeticPolicy) (ending : Terminator) (ss : List Stmt)
    (hss : ∀ s ∈ ss, stmtRows s + 2 ≤ W) :
    ∀ Γ position, Γ.length + bodyGrowth ss + 2 ≤ W → FactsWithin W Γ →
      (checkCoreBodyWithW policy Δ Γ position ss ending).cost ≤
        bodyWork ss * W + 2 * ((Γ.length + bodyGrowth ss) * W) + 9 * W := by
  induction ss with
  | nil =>
    intro Γ position hΓ _
    simp only [bodyGrowth, Nat.add_zero] at hΓ
    simp only [checkCoreBodyWithW, Checker.cost, bodyWork, bodyGrowth, Nat.add_zero, Nat.zero_mul,
      Nat.zero_add]
    have := checkEndW_cost hΔ hW Γ ending hΓ
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_of_eq (mapReject_cost _ _))
      (rest := 0) fun _ _ => Nat.le_refl 0)) ?_
    omega
  | cons s rest ih =>
    intro Γ position hΓ hF
    simp only [bodyGrowth] at hΓ
    have hs := hss s (List.mem_cons_self ..)
    have hstmt := checkStmtWithW_cost hΔ policy Γ s (by omega) hF hs
    simp only [checkCoreBodyWithW, Checker.cost, bodyWork, bodyGrowth]
    rw [Nat.add_mul (stmtWork s + 1), Nat.add_mul (stmtWork s), Nat.one_mul]
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le (Nat.le_trans (Nat.le_of_eq (mapReject_cost _ _)) hstmt)
      (rest := bodyWork rest * W + 2 * ((Γ.length + (stmtGrowth s + bodyGrowth rest)) * W) + 9 * W)
      fun Γ₁ h₁ => ?_)) (by omega)
    have h₁' := mapReject_outcome_ok h₁
    rw [checkStmtWithW_outcome] at h₁'
    have hfields : ∀ name fs, (∃ b t, s = .let_ b t (.mk name fs)) ∨
        (∃ n pat, s = .letStruct n pat (.mk name fs)) → fs.length ≤ W := by
      rintro name fs (⟨b, t, rfl⟩ | ⟨n, pat, rfl⟩) <;> simp [stmtRows, Expr.atoms] at hs <;> omega
    obtain ⟨hl, hF₁⟩ := checkStmtWith_growth (verdictOf_eq_ok h₁') hF hfields
    have hmono : (Γ₁.length + bodyGrowth rest) * W ≤ (Γ.length + (stmtGrowth s + bodyGrowth rest)) * W :=
      Nat.mul_le_mul_right W (by omega)
    refine Nat.le_trans (cost_bind_le (ih (fun s hs => hss s (List.mem_cons_of_mem _ hs)) Γ₁ (position + 1)
      (by omega) hF₁) (rest := 0) fun _ _ => Nat.le_refl 0) ?_
    omega

/-- A declaration list's checking work, in units of the width. -/
def declWork : Decls → Nat
  | [] => 1
  | d :: rest => d.fields.length + 3 + declWork rest

theorem checkDeclsFromW_cost {W : Nat} (Δ : Decls) (hfields : ∀ d ∈ Δ, d.fields.length + 2 ≤ W) :
    ∀ seen index, seen.length + Δ.length + 2 ≤ W → (checkDeclsFromW seen index Δ).cost ≤ declWork Δ * W := by
  induction Δ with
  | nil => intro _ _ h; simp [checkDeclsFromW, Checker.cost, declWork]; omega
  | cons d rest ih =>
    intro seen index h
    simp only [List.length_cons] at h
    have hd := hfields d (List.mem_cons_self ..)
    simp only [checkDeclsFromW, Checker.cost, declWork]
    rw [Nat.add_mul (d.fields.length + 3), Nat.add_mul d.fields.length 3]
    have hmem := memW_cost (R := Refusal) d.name seen
    have hrep := firstRepeatedW_cost_le (R := Refusal) (d.fields.map Prod.fst) (W := W) (by simpa using hd)
    rw [List.length_map] at hrep
    have hrest := ih (fun d hd => hfields d (List.mem_cons_of_mem _ hd)) (d.name :: seen) (index + 1)
      (by simp only [List.length_cons]; omega)
    refine Nat.le_trans (Nat.succ_le_succ (cost_bind_le hmem
      (rest := W + ((d.fields.length * W + W) + (0 + declWork rest * W))) fun repeated _ => ?_)) (by omega)
    split
    · simp [cost_refuse]
    · split
      · simp [cost_refuse]
      · refine cost_bind_le (Nat.le_trans (Nat.le_of_eq (chargeRows_cost _)) (by omega)) fun _ _ => ?_
        refine cost_bind_le hrep fun found _ => ?_
        exact cost_bind_le (Nat.le_of_eq (rejectFoundW_cost found _)) fun _ _ => hrest

/-- The written rows of a declaration list: its declarations and their fields. -/
def declRows : Decls → Nat
  | [] => 0
  | d :: rest => d.fields.length + 1 + declRows rest

/-- The written rows of a body's statements. -/
def bodyRows : List Stmt → Nat
  | [] => 0
  | s :: ss => stmtRows s + bodyRows ss

/-- The program's units: declaration work, statement work, and the end's scans of every local. -/
def coreUnits (p : Program) : Nat := declWork p.decls + bodyWork p.body + 2 * bodyGrowth p.body + 9

/-- The program's width: no scan is longer than its written rows and the locals it can bind. -/
def coreScan (p : Program) : Nat := declRows p.decls + bodyRows p.body + bodyGrowth p.body + 3

theorem declRows_fields (Δ : Decls) : ∀ d ∈ Δ, d.fields.length ≤ declRows Δ := by
  induction Δ with
  | nil => intro d hd; cases hd
  | cons d' rest ih =>
    intro d hd
    rcases List.mem_cons.mp hd with rfl | hd
    · simp [declRows]; omega
    · have := ih d hd; simp [declRows]; omega

theorem declRows_length (Δ : Decls) : Δ.length ≤ declRows Δ := by
  induction Δ with
  | nil => simp [declRows]
  | cons d rest ih => simp [declRows]; omega

theorem bodyRows_stmt (ss : List Stmt) : ∀ s ∈ ss, stmtRows s ≤ bodyRows ss := by
  induction ss with
  | nil => intro s hs; cases hs
  | cons s' rest ih =>
    intro s hs
    rcases List.mem_cons.mp hs with rfl | hs
    · simp [bodyRows]
    · have := ih s hs; simp [bodyRows]; omega

theorem checkProgramWithW_cost (policy : ArithmeticPolicy) (p : Program) :
    (checkProgramWithW policy p).cost ≤ coreUnits p * coreScan p := by
  have hl := declRows_length p.decls
  have hf := declRows_fields p.decls
  have hb := bodyRows_stmt p.body
  have hΔ : DeclsFit (coreScan p) p.decls :=
    ⟨by unfold coreScan; omega, fun d hd => by have := hf d hd; unfold coreScan; omega⟩
  have hdecls := checkDeclsFromW_cost (W := coreScan p) p.decls hΔ.fields [] 0
    (by simp only [List.length_nil]; unfold coreScan; omega)
  have hbody := checkCoreBodyWithW_cost hΔ (by unfold coreScan; omega) policy p.ending p.body
    (fun s hs => by have := hb s hs; unfold coreScan; omega) [] 0
    (by simp only [List.length_nil]; unfold coreScan; omega) (fun _ h => by cases h)
  simp only [List.length_nil, Nat.zero_add] at hbody
  unfold checkProgramWithW coreUnits
  rw [Nat.add_mul, Nat.add_mul, Nat.add_mul, Nat.mul_assoc]
  exact Nat.le_trans (cost_bind_le hdecls (rest := _) fun _ _ => hbody) (by omega)

/-- With the bound as budget, the metered checker reaches `checkProgramWith`'s result. -/
theorem checkProgramWithW_run (policy : ArithmeticPolicy) (p : Program) :
    ((checkProgramWithW policy p).run (coreUnits p * coreScan p)).1 =
      verdictOf (checkProgramWith policy p) := by
  rw [Checker.run_of_cost_le _ (checkProgramWithW_cost policy p), checkProgramWithW_outcome]

end Cost

end Concrete.Frontend.Work
