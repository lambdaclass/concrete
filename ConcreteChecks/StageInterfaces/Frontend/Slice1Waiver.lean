import ConcreteSpec.Spec.Slice1Checker

/-! The Slice 1 Core checker with one guard occurrence waived, for the mutation controls (R-0499).

A rule-breaking mutant isolates its obligation when waiving the one guard occurrence and failed
condition its first refusal reports, with that guard's ordinary effect, leaves a program every
other obligation admits. `checkBodyW` is the Core body checker (`checkCoreBodyWith`,
`ConcreteSpec/Spec/Slice1Checker.lean`) instrumented with a `Waiver`; `checkBodyW_none` proves
that with nothing waived it is that checker, on every body, so a waived run differs from the real
checker only at the waived occurrence, whose effect each constructor of `Waiver` states. A read
waiver names the statement, the operand slot, the binding and the one `ReadAllowed` condition, so
a read that fails two conditions (a copy of a moved linear local) still fails the other. -/

namespace ConcreteChecks.StageInterfaces.Frontend.Slice1Waiver

open ConcreteSpec
open ConcreteSpec.Core (AList)
open ConcreteSpec.Admission (Reason Refusal Discharge Fault)

/-- The condition of `ReadAllowed` a read fails, in the order `useAtom` checks them. -/
inductive ReadCause where
  /-- The local is not live: it was moved. -/
  | moved
  /-- A copy of a local whose type is not `Copy`. -/
  | copyOfLinear
  /-- A move of a local whose type is `Copy`. -/
  | moveOfCopy
  deriving DecidableEq

/-- One guard occurrence to waive, with its ordinary effect. Positions are Core positions: a
statement's index, or the body's length for the terminator. -/
inductive Waiver where
  | none
  /-- Condition `cause` of `ReadAllowed` on the read of `x` in operand `slot` at `position`. A
  waived `moved` lets the read proceed as a read of a live local, so its mode is still checked; a
  waived mode check reads with the mode written: a copy marks `x` used, a move also consumes it. -/
  | read (position slot : Nat) (x : Var) (cause : ReadCause)
  /-- `WildcardPermitted` at `position`: the value is dropped. -/
  | discard (position : Nat)
  /-- The arithmetic evidence of the statement at `position` (`ProgramPermitted`): the operation
  is admitted, as under the runtime policy. -/
  | evidence (position : Nat)
  /-- `ReturnDischarged`'s consumption clause for `x`: a live linear `x` may remain at `return`. -/
  | live (x : Var)
  /-- The use clause of `ReturnDischarged` or `AbortReady` for `x`: `x` may be unused at the
  terminator. -/
  | used (x : Var)
  deriving DecidableEq

namespace Waiver

def reads : Waiver → Nat → Nat → ReadCause → Var → Bool
  | .read p s x c, position, slot, cause, y => p == position && s == slot && c == cause && x == y
  | _, _, _, _, _ => false

def discards : Waiver → Nat → Bool
  | .discard p, position => p == position
  | _, _ => false

def evidences : Waiver → Nat → Bool
  | .evidence p, position => p == position
  | _, _ => false

def lives : Waiver → Var → Bool
  | .live x, y => x == y
  | _, _ => false

def uses : Waiver → Var → Bool
  | .used x, y => x == y
  | _, _ => false

/-- The waiver of exactly the guard occurrence and failed condition a refusal reports, if it is
one a waiver can lift. -/
def ofRefusal : Refusal → Option Waiver
  | .atPosition k (.operand s) (.movedBinding x) => some (.read k s x .moved)
  | .atPosition k (.operand s) (.copyOfLinear x) => some (.read k s x .copyOfLinear)
  | .atPosition k (.operand s) (.moveOfCopy x) => some (.read k s x .moveOfCopy)
  | .atPosition k .binder (.discardLinear _) => some (.discard k)
  | .atPosition k .operation .additionOverflowUnproven => some (.evidence k)
  | .atPosition _ .operation (.liveLinearBinding x) => some (.live x)
  | .atPosition _ .operation (.unusedBinding x) => some (.used x)
  | _ => Option.none

end Waiver

/-- `useAtom` with the conditions `waived` names lifted for this operand. -/
def useAtomW (waived : ReadCause → Var → Bool) (Δ : Decls) (Γ : Ctx) : Atom → Except Reason Ctx
  | .int _ _ | .bool _ => .ok Γ
  | .copy x => match AList.lookup Γ x with
    | some e =>
      if e.live || waived .moved x then
        if e.ty.isCopy Δ || waived .copyOfLinear x then .ok (ctxMark Γ x false)
        else .error (.copyOfLinear x)
      else .error (.movedBinding x)
    | none => .error (.unknownBinding x)
  | .move x => match AList.lookup Γ x with
    | some e =>
      if e.live || waived .moved x then
        if e.ty.isCopy Δ && !waived .moveOfCopy x then .error (.moveOfCopy x)
        else .ok (ctxMark Γ x true)
      else .error (.movedBinding x)
    | none => .error (.unknownBinding x)

def readAtomsW (waived : Nat → ReadCause → Var → Bool) (Δ : Decls) (Γ : Ctx) (slot : Nat) :
    List Atom → Except Fault Ctx
  | [] => .ok Γ
  | a :: as => match useAtomW (waived slot) Δ Γ a with
    | .ok Γ₁ => readAtomsW waived Δ Γ₁ (slot + 1) as
    | .error reason => .error (.operand slot, reason)

def checkStmtExprW (w : Waiver) (position : Nat) (evidence : Ctx → Expr → Bool) (Δ : Decls)
    (Γ : Ctx) (t : Ty) (e : Expr) : Except Fault Ctx := do
  requireExprType Δ Γ.tys t e
  let next ← readAtomsW (w.reads position) Δ Γ 0 e.atoms
  if evidence Γ e || w.evidences position then .ok next
  else .error (.operation, .additionOverflowUnproven)

def checkStmtW (w : Waiver) (position : Nat) (evidence : Ctx → Expr → Bool) (Δ : Decls) (Γ : Ctx) :
    Stmt → Except Fault Ctx
  | .let_ (.name x) t e => do
    if Fresh Γ x then
      let next ← checkStmtExprW w position evidence Δ Γ t e
      .ok ((x, { ty := t, live := true, used := false, known := knownExpr Γ e,
                 kfields := knownFields Γ e }) :: next)
    else .error (.binder, .duplicateBinding x)
  | .let_ .wild t e => do
    let next ← checkStmtExprW w position evidence Δ Γ t e
    if t.isCopy Δ || w.discards position then .ok next else .error (.binder, .discardLinear t)
  | .letStruct s pat e => do
    let next ← checkStmtExprW w position evidence Δ Γ (.struct s) e
    let some d := findDecl Δ s | .error (.binder, .unknownStruct s)
    (checkPattern d pat).mapError ((.binder, ·))
    (checkPatternBinders next pat).mapError ((.binder, ·))
    .ok (bindPat d (knownFields Γ e) pat next)

def finishChecksW (w : Waiver) (Δ : Decls) (atReturn : Bool) : Ctx → Except Reason Unit
  | [] => .ok ()
  | (x, entry) :: rest =>
    if atReturn && !entry.ty.isCopy Δ && entry.live && !w.lives x then .error (.liveLinearBinding x)
    else if entry.used || w.uses x then finishChecksW w Δ atReturn rest
    else .error (.unusedBinding x)

def checkEndW (w : Waiver) (position : Nat) (Δ : Decls) (Γ : Ctx) : Terminator → Except Fault Unit
  | .abort _ => (finishChecksW w Δ false Γ).mapError ((.operation, ·))
  | .ret r => do
    requireExprType Δ Γ.tys (.scalar (.int .u8)) (.atom r)
    let next ← (useAtomW (w.reads position 0) Δ Γ r).mapError ((.operand 0, ·))
    (finishChecksW w Δ true next).mapError ((.operation, ·))

def checkBodyW (w : Waiver) (policy : ArithmeticPolicy) (Δ : Decls) (Γ : Ctx) (position : Nat) :
    List Stmt → Terminator → Except Refusal (List Discharge)
  | [], ending => match checkEndW w position Δ Γ ending with
    | .ok () => .ok []
    | .error (locus, reason) => .error (.atPosition position locus reason)
  | s :: ss, ending => match checkStmtW w position policy.permits Δ Γ s with
    | .error (locus, reason) => .error (.atPosition position locus reason)
    | .ok Γ₁ => match checkBodyW w policy Δ Γ₁ (position + 1) ss ending with
      | .error refusal => .error refusal
      | .ok tail => .ok ((policy.discharge position Γ s).toList ++ tail)

/-! ### With nothing waived, the instrumented checker is the Core checker -/

theorem useAtomW_none (Δ : Decls) (Γ : Ctx) (a : Atom) :
    useAtomW (fun _ _ => false) Δ Γ a = useAtom Δ Γ a := by
  cases a <;> simp only [useAtomW, useAtom, Bool.or_false, Bool.not_false, Bool.and_true] <;> rfl

theorem readAtomsW_none (Δ : Decls) (Γ : Ctx) (slot : Nat) (as : List Atom) :
    readAtomsW (fun _ _ _ => false) Δ Γ slot as = readAtoms Δ Γ slot as := by
  induction as generalizing Γ slot with
  | nil => rfl
  | cons a as ih => simp only [readAtomsW, readAtoms, useAtomW_none, ih]; rfl

private theorem reads_none (position : Nat) :
    Waiver.none.reads position = fun _ _ _ => false := rfl
private theorem reads_none_slot (position slot : Nat) :
    Waiver.none.reads position slot = fun _ _ => false := rfl
private theorem discards_none (position : Nat) : Waiver.none.discards position = false := rfl
private theorem evidences_none (position : Nat) : Waiver.none.evidences position = false := rfl
private theorem lives_none (x : Var) : Waiver.none.lives x = false := rfl
private theorem uses_none (x : Var) : Waiver.none.uses x = false := rfl

theorem checkStmtW_none (position : Nat) (evidence : Ctx → Expr → Bool) (Δ : Decls) (Γ : Ctx)
    (s : Stmt) : checkStmtW .none position evidence Δ Γ s = checkStmtWith evidence Δ Γ s := by
  cases s with
  | let_ b t e =>
    cases b <;> simp only [checkStmtW, checkStmtWith, checkStmtExprW, checkStmtExprWith, reads_none,
      readAtomsW_none, evidences_none, discards_none, Bool.or_false] <;> rfl
  | letStruct s pat e =>
    simp only [checkStmtW, checkStmtWith, checkStmtExprW, checkStmtExprWith, reads_none,
      readAtomsW_none, evidences_none, Bool.or_false]; rfl

theorem finishChecksW_none (Δ : Decls) (atReturn : Bool) (Γ : Ctx) :
    finishChecksW .none Δ atReturn Γ = finishChecks Δ atReturn Γ := by
  induction Γ with
  | nil => rfl
  | cons b rest ih =>
    obtain ⟨x, entry⟩ := b
    simp only [finishChecksW, finishChecks, lives_none, uses_none, Bool.not_false,
      Bool.and_true, Bool.or_false, ih]

theorem checkEndW_none (position : Nat) (Δ : Decls) (Γ : Ctx) (ending : Terminator) :
    checkEndW .none position Δ Γ ending = checkEnd Δ Γ ending := by
  cases ending <;> simp only [checkEndW, checkEnd, finishChecksW_none, reads_none_slot,
    useAtomW_none]

/-- With nothing waived, the instrumented checker is `checkCoreBodyWith`, on every body. -/
theorem checkBodyW_none (policy : ArithmeticPolicy) (Δ : Decls) (Γ : Ctx) (position : Nat)
    (ss : List Stmt) (ending : Terminator) :
    checkBodyW .none policy Δ Γ position ss ending = checkCoreBodyWith policy Δ Γ position ss ending := by
  induction ss generalizing Γ position with
  | nil => simp only [checkBodyW, checkCoreBodyWith, checkEndW_none]; rfl
  | cons s ss ih => simp only [checkBodyW, checkCoreBodyWith, checkStmtW_none, ih]; rfl

/-! ### Isolation -/

/-- The first Core refusal of a program whose declarations are admitted, with the waiver of
exactly the guard occurrence and failed condition it reports. -/
def firstWaiver (p : Program) : Option (Refusal × Waiver) :=
  match checkDecls p.decls, checkCoreBody p.decls [] 0 p.body p.ending with
  | .ok (), .error refusal => (Waiver.ofRefusal refusal).map (refusal, ·)
  | _, _ => Option.none

/-- A program's first Core refusal is isolated: its declarations are admitted, the Core checker
refuses its body, and waiving exactly the guard occurrence and failed condition that refusal
reports (for a read: its position, operand slot, binding and `ReadAllowed` condition) admits the
body. -/
def isolated (p : Program) : Bool :=
  match firstWaiver p with
  | some (_, w) => (checkBodyW w .static p.decls [] 0 p.body p.ending).isOk
  | Option.none => false

end ConcreteChecks.StageInterfaces.Frontend.Slice1Waiver
