import ConcreteSpec.StageInterface

namespace ConcreteSpec

/-- Reserve the full byte widths for a nominal comparison, even when it
can tell the names apart before reading every byte. -/
def nominalComparisonWork (left right : Name) : Nat :=
  left.text.utf8ByteSize + right.text.utf8ByteSize + 1

/-- Lookup reports the first matching declaration and preserves the work
already done when no declaration sameName. -/
def findDeclWithWork (name : Name) : Decls → Option StructDecl × Nat
  | [] => (none, 1)
  | declaration :: rest =>
    let work := nominalComparisonWork declaration.name name + 1
    if declaration.name == name then (some declaration, work)
    else
      let tail := findDeclWithWork name rest
      (tail.1, work + tail.2)

theorem findDeclWithWork_result (decls : Decls) (name : Name) :
    (findDeclWithWork name decls).1 = findDecl decls name := by
  induction decls with
  | nil => rfl
  | cons declaration rest ih =>
    by_cases sameName : (declaration.name == name) = true <;>
      simp [findDeclWithWork, findDecl, sameName, ih]

theorem findDeclWithWork_bound (decls : Decls) (name : Name) :
    (findDeclWithWork name decls).2 ≤
      1 + (decls.map fun declaration => nominalComparisonWork declaration.name name + 1).sum := by
  induction decls with
  | nil => exact Nat.le_refl 1
  | cons declaration rest ih =>
    simp only [findDeclWithWork, List.map_cons, List.sum_cons]
    split <;> omega

def Ty.isCopyWithWork (decls : Decls) : Ty → Bool × Nat
  | .scalar _ => (true, 1)
  | .struct name =>
    let found := findDeclWithWork name decls
    ((found.1.map (·.copy)).getD false, found.2 + 1)

theorem Ty.isCopyWithWork_result (decls : Decls) (ty : Ty) :
    (ty.isCopyWithWork decls).1 = ty.isCopy decls := by
  cases ty with
  | scalar => rfl
  | struct name =>
    simp only [isCopyWithWork, isCopy, findDeclWithWork_result]
    cases findDecl decls name <;> rfl

end ConcreteSpec

namespace ConcreteSpec.IndexedContext
open Admission (AtomTypeFailure Reason Fault)

private def inspectBindingTypeWithWork (ctx : IndexedContext) (x : Var) :
    Except AtomTypeFailure Ty × Nat :=
  let found := ctx.lookupWithWork x
  let result := match found.1.map Entry.ty with
    | some ty => .ok ty
    | none => .error (.unbound x)
  (result, found.2 + 1)

def inferAtomTypeWithWork (ctx : IndexedContext) : Atom → Except AtomTypeFailure Ty × Nat
  | .int ty value =>
    let width := value.natAbs.log2 + 1
    let result := if ty.inRange value then .ok (.scalar (.int ty)) else .error (.outOfRange ty value)
    (result, 4 * width + 4)
  | .bool _ => (.ok (.scalar .bool), 1)
  | .copy x | .move x => inspectBindingTypeWithWork ctx x

theorem inferAtomTypeWithWork_result (ctx : IndexedContext) (atom : Atom) :
    (inferAtomTypeWithWork ctx atom).1 = inferAtomType ctx atom := by
  cases atom with
  | int | bool => rfl
  | copy x | move x =>
    simp only [inferAtomTypeWithWork, inspectBindingTypeWithWork, lookupWithWork_result, inferAtomType]
    cases (ctx.lookup x).map Entry.ty <;> rfl

private def useBindingWithWork (decls : Decls) (ctx : IndexedContext) (x : Var) (moved : Bool) :
    Except Reason IndexedContext × Nat :=
  let found := ctx.lookupWithWork x
  match found.1 with
  | none => (.error (.unknownBinding x), found.2 + 1)
  | some entry =>
    if entry.live then
      let copy := entry.ty.isCopyWithWork decls
      let work := found.2 + copy.2 + 2
      if copy.1 == moved then
        (.error (if moved then .moveOfCopy x else .copyOfLinear x), work)
      else
        let next := ctx.markWithWork x moved entry
        (.ok next.1, work + next.2)
    else (.error (.movedBinding x), found.2 + 2)

def useAtomWithWork (decls : Decls) (ctx : IndexedContext) : Atom → Except Reason IndexedContext × Nat
  | .int _ _ | .bool _ => (.ok ctx, 1)
  | .copy x => useBindingWithWork decls ctx x false
  | .move x => useBindingWithWork decls ctx x true

theorem useAtomWithWork_result (decls : Decls) (ctx : IndexedContext) (atom : Atom) :
    (useAtomWithWork decls ctx atom).1 = useAtom decls ctx atom := by
  cases atom with
  | int | bool => rfl
  | copy x | move x =>
    simp only [useAtomWithWork, useBindingWithWork, lookupWithWork_result, useAtom]
    cases found : ctx.lookup x with
    | none => rfl
    | some entry =>
      cases live : entry.live <;> cases copy : entry.ty.isCopy decls <;>
        simp [live, Ty.isCopyWithWork_result, copy, markWithWork_result]

private def readAtomsFromWithWork (decls : Decls) :
    IndexedContext → Nat → List Atom → Nat → Except Fault IndexedContext × Nat
  | ctx, _, [], work => (.ok ctx, work)
  | ctx, slot, atom :: rest, work =>
    let checked := useAtomWithWork decls ctx atom
    match checked.1 with
    | .error reason => (.error (.operand slot, reason), work + checked.2 + 1)
    | .ok next => readAtomsFromWithWork decls next (slot + 1) rest (work + checked.2 + 1)

def readAtomsWithWork (decls : Decls) (ctx : IndexedContext) (slot : Nat) (atoms : List Atom) :
    Except Fault IndexedContext × Nat :=
  readAtomsFromWithWork decls ctx slot atoms 0

private theorem readAtomsFromWithWork_result (decls : Decls) (ctx : IndexedContext)
    (slot : Nat) (atoms : List Atom) (work : Nat) :
    (readAtomsFromWithWork decls ctx slot atoms work).1 = readAtoms decls ctx slot atoms := by
  induction atoms generalizing ctx slot work with
  | nil => rfl
  | cons atom rest ih =>
    simp only [readAtomsFromWithWork, useAtomWithWork_result, readAtoms]
    cases useAtom decls ctx atom <;> simp [ih]

theorem readAtomsWithWork_result (decls : Decls) (ctx : IndexedContext) (slot : Nat) (atoms : List Atom) :
    (readAtomsWithWork decls ctx slot atoms).1 = readAtoms decls ctx slot atoms :=
  readAtomsFromWithWork_result decls ctx slot atoms 0


private def passWork {ε α β : Type} (ran : Except ε α × Nat)
    (next : α → Except ε β × Nat) : Except ε β × Nat :=
  match ran.1 with
  | .error why => (.error why, ran.2)
  | .ok value =>
    let tail := next value
    (tail.1, ran.2 + tail.2)

private theorem passWork_result {ε α β : Type} (ran : Except ε α × Nat)
    (next : α → Except ε β × Nat) :
    (passWork ran next).1 = ran.1.bind (fun value => (next value).1) := by
  rcases ran with ⟨result, work⟩
  cases result <;> rfl

private def passFault {ε ε' α : Type} (convert : ε → ε') (result : Except ε α × Nat) :
    Except ε' α × Nat :=
  (result.1.mapError convert, result.2)

private def inferAddOperandWithWork (ctx : IndexedContext) (atom : Atom) :
    Except Reason IntTy × Nat :=
  let typed := inferAtomTypeWithWork ctx atom
  let result :=
    match typed.1 with
    | .ok (.scalar (.int ty)) => .ok ty
    | .ok actual => .error (.additionOperandType atom (.wrongType actual))
    | .error cause => .error (.additionOperandType atom (.atomFailure cause))
  (result, typed.2 + 1)

private theorem inferAddOperandWithWork_result (ctx : IndexedContext) (atom : Atom) :
    (inferAddOperandWithWork ctx atom).1 = inferAddOperand ctx atom := by
  simp only [inferAddOperandWithWork, inferAtomTypeWithWork_result, inferAddOperand]
  cases inferAtomType ctx atom with
  | error => rfl
  | ok value =>
    cases value with
    | struct => rfl
    | scalar ty => cases ty <;> rfl


open StageInterface (StraightExpr)

private def inferConstructWithWork (decls : Decls) (name : Name) : Except Fault Ty × Nat :=
  let found := findDeclWithWork name decls
  let result :=
    match found.1 with
    | none => .error (.constructorName, .unknownStruct name)
    | some d =>
      match d.fields with
      | [] => .ok (.struct name)
      | field :: _ => .error (.operation, .missingStructField d.name field.1)
  (result, found.2 + 2)

private theorem inferConstructWithWork_result (decls : Decls) (ctx : IndexedContext) (name : Name) :
    (inferConstructWithWork decls name).1 = inferExprType decls ctx (.mk name []) := by
  simp only [inferConstructWithWork, findDeclWithWork_result, inferExprType]
  cases found : findDecl decls name with
  | none => rfl
  | some declaration =>
    cases fields : declaration.fields <;>
      simp [checkFields, firstRepeated?, rejectFound, checkFieldTypes, fields,
        Core.AList.lookup, Bind.bind, Except.bind]

private def inferStraightAtomWithWork (ctx : IndexedContext) (atom : Atom) : Except Fault Ty × Nat :=
  passFault (fun
    | .unbound x => (.operand 0, .unknownBinding x)
    | .outOfRange ty n => (.operand 0, .literalOutOfRange ty n)) (inferAtomTypeWithWork ctx atom)

private def inferStraightAddWithWork (ctx : IndexedContext) (left right : Atom) : Except Fault Ty × Nat :=
  passWork (passFault ((.operand 0, ·)) (inferAddOperandWithWork ctx left)) fun leftTy =>
    passWork (passFault ((.operand 1, ·)) (inferAddOperandWithWork ctx right)) fun rightTy =>
      (if leftTy = rightTy then .ok (.scalar (.int leftTy))
        else .error (.operation, .additionTypeMismatch left right leftTy rightTy), 1)

def inferStraightExprWithWork (decls : Decls) (ctx : IndexedContext) :
    StraightExpr → Except Fault Ty × Nat
  | .scalar (.atom atom) => inferStraightAtomWithWork ctx atom.toCore
  | .scalar (.add left right) => inferStraightAddWithWork ctx left.toCore right.toCore
  | .move x => inferStraightAtomWithWork ctx (.move x)
  | .construct name => inferConstructWithWork decls name

theorem inferStraightExprWithWork_result (decls : Decls) (ctx : IndexedContext) (expr : StraightExpr) :
    (inferStraightExprWithWork decls ctx expr).1 = inferExprType decls ctx expr.toCore := by
  cases expr with
  | scalar expr =>
    cases expr <;> simp [inferStraightExprWithWork, StraightExpr.toCore, Slice0.Expr.toCore,
      inferStraightAtomWithWork, inferStraightAddWithWork, inferExprType, passFault, passWork_result,
      inferAtomTypeWithWork_result, inferAddOperandWithWork_result, Bind.bind]
    all_goals rfl
  | move x =>
    simp only [inferStraightExprWithWork, StraightExpr.toCore, inferStraightAtomWithWork,
      inferExprType, passFault, inferAtomTypeWithWork_result]
    rfl
  | construct name => exact inferConstructWithWork_result decls ctx name


private def knownAtomWithWork (ctx : IndexedContext) : Atom → Option Scalar × Nat
  | .int ty value => (some (.int ty value), 1)
  | .bool value => (some (.bool value), 1)
  | .copy x =>
    let found := ctx.lookupWithWork x
    (found.1.bind Entry.known, found.2 + 1)
  | .move _ => (none, 1)

private theorem knownAtomWithWork_result (ctx : IndexedContext) (atom : Atom) :
    (knownAtomWithWork ctx atom).1 = knownAtom ctx atom := by
  cases atom <;> simp [knownAtomWithWork, knownAtom, lookupWithWork_result]

private def knownAddWithWork (ctx : IndexedContext) (left right : Atom) : Option Scalar × Nat :=
  let l := knownAtomWithWork ctx left
  let r := knownAtomWithWork ctx right
  let spent := l.2 + r.2 + 1
  match l.1, r.1 with
  | some (.int ty a), some (.int other b) =>
    let width := a.natAbs.log2 + b.natAbs.log2 + 2
    let result := if ty = other ∧ ty.inRange (a + b) = true then some (.int ty (a + b)) else none
    (result, spent + 16 * width)
  | _, _ => (none, spent)

private theorem knownAddWithWork_result (ctx : IndexedContext) (left right : Atom) :
    (knownAddWithWork ctx left right).1 = knownExpr ctx (.add left right) := by
  simp only [knownAddWithWork, knownAtomWithWork_result, knownExpr]
  cases knownAtom ctx left with
  | none => rfl
  | some value =>
    cases value with
    | bool => rfl
    | int =>
      cases knownAtom ctx right with
      | none => rfl
      | some value => cases value <;> rfl

def knownStraightExprWithWork (ctx : IndexedContext) : StraightExpr → Option Scalar × Nat
  | .scalar (.atom atom) => knownAtomWithWork ctx atom.toCore
  | .scalar (.add left right) => knownAddWithWork ctx left.toCore right.toCore
  | .move _ | .construct _ => (none, 1)

theorem knownStraightExprWithWork_result (ctx : IndexedContext) (expr : StraightExpr) :
    (knownStraightExprWithWork ctx expr).1 = knownExpr ctx expr.toCore := by
  cases expr with
  | scalar scalar =>
    cases scalar <;>
      simp [knownStraightExprWithWork, StraightExpr.toCore, Slice0.Expr.toCore, knownExpr,
        knownAtomWithWork_result, knownAddWithWork_result]
    all_goals rfl
  | move | construct => rfl

private def fieldsOfBindingWithWork (ctx : IndexedContext) (x : Var) :
    List (Name × Option Scalar) × Nat :=
  let found := ctx.lookupWithWork x
  ((found.1.map Entry.kfields).getD [], found.2 + 1)

def knownStraightFieldsWithWork (ctx : IndexedContext) : StraightExpr → List (Name × Option Scalar) × Nat
  | .scalar (.atom (.var x)) | .move x => fieldsOfBindingWithWork ctx x
  | _ => ([], 1)

theorem knownStraightFieldsWithWork_result (ctx : IndexedContext) (expr : StraightExpr) :
    (knownStraightFieldsWithWork ctx expr).1 = knownFields ctx expr.toCore := by
  cases expr with
  | scalar scalar =>
    cases scalar with
    | add => rfl
    | atom atom =>
      cases atom with
      | lit => rfl
      | var x =>
        simp only [knownStraightFieldsWithWork, fieldsOfBindingWithWork, lookupWithWork_result,
          StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, knownFields, knownFieldsAtom]
        cases ctx.lookup x <;> rfl
  | construct => rfl
  | move x =>
    simp only [knownStraightFieldsWithWork, fieldsOfBindingWithWork, lookupWithWork_result,
      StraightExpr.toCore, knownFields, knownFieldsAtom]
    cases ctx.lookup x <;> rfl

private def atomBoundsWithWork (ctx : IndexedContext) : Atom → Option (IntTy × Int × Int) × Nat
  | .int ty n => (some (ty, n, n), 1)
  | .bool _ | .move _ => (none, 1)
  | .copy x =>
    let found := ctx.lookupWithWork x
    let result := match found.1 with
      | some entry => match entry.ty, entry.known with
        | .scalar (.int ty), some (.int _ n) => some (ty, n, n)
        | .scalar (.int ty), _ => some (ty, ty.min, ty.max)
        | _, _ => none
      | none => none
    (result, found.2 + 1)

private theorem atomBoundsWithWork_result (ctx : IndexedContext) (atom : Atom) :
    (atomBoundsWithWork ctx atom).1 = atomBounds ctx atom := by
  cases atom <;> simp [atomBoundsWithWork, atomBounds, lookupWithWork_result]
  all_goals rfl

private def permitsAdditionWithWork (ctx : IndexedContext) (left right : Atom) : Bool × Nat :=
  let l := atomBoundsWithWork ctx left
  let r := atomBoundsWithWork ctx right
  let spent := l.2 + r.2 + 1
  match l.1, r.1 with
  | some (ty, a, b), some (other, c, d) =>
    let width := a.natAbs.log2 + b.natAbs.log2 + c.natAbs.log2 + d.natAbs.log2 + 4
    let result := decide (ty = other ∧ ty.min ≤ a + c ∧ b + d ≤ ty.max)
    (result, spent + 16 * width)
  | _, _ => (false, spent)

private theorem permitsAdditionWithWork_result (ctx : IndexedContext) (left right : Atom) :
    (permitsAdditionWithWork ctx left right).1 = admitted ctx (.add left right) := by
  simp only [permitsAdditionWithWork, atomBoundsWithWork_result, admitted]
  cases atomBounds ctx left <;> cases atomBounds ctx right <;> rfl

def permitsStraightWithWork (policy : ArithmeticPolicy) (ctx : IndexedContext) :
    StraightExpr → Bool × Nat
  | .scalar (.add left right) =>
    match policy with
    | .static => permitsAdditionWithWork ctx left.toCore right.toCore
    | .runtime => (true, 1)
  | _ => (true, 1)

theorem permitsStraightWithWork_result (policy : ArithmeticPolicy) (ctx : IndexedContext)
    (expr : StraightExpr) :
    (permitsStraightWithWork policy ctx expr).1 = permits policy ctx expr.toCore := by
  cases policy <;> cases expr with
  | scalar scalar =>
    cases scalar <;>
      simp [permitsStraightWithWork, permits, StraightExpr.toCore, Slice0.Expr.toCore,
        permitsAdditionWithWork_result, admitted]
    all_goals rfl
  | move | construct => rfl

private def tyComparisonWork (left right : Ty) : Nat :=
  match left, right with
  | .struct a, .struct b => nominalComparisonWork a b
  | _, _ => 1

def requireStraightTypeWithWork (decls : Decls) (ctx : IndexedContext) (expected : Ty)
    (expr : StraightExpr) : Except Fault Unit × Nat :=
  passWork (inferStraightExprWithWork decls ctx expr) fun actual =>
    (if actual = expected then .ok ()
      else .error (expr.toCore.resultLocus, .expressionType expected actual),
      tyComparisonWork actual expected)

theorem requireStraightTypeWithWork_result (decls : Decls) (ctx : IndexedContext) (expected : Ty)
    (expr : StraightExpr) :
    (requireStraightTypeWithWork decls ctx expected expr).1 = requireExprType decls ctx expected expr.toCore := by
  simp [requireStraightTypeWithWork, passWork_result, inferStraightExprWithWork_result,
    requireExprType, Bind.bind]

private def straightAtoms : StraightExpr → List Atom
  | .scalar (.atom atom) => [atom.toCore]
  | .scalar (.add left right) => [left.toCore, right.toCore]
  | .move x => [.move x]
  | .construct _ => []

private theorem straightAtoms_result (expr : StraightExpr) :
    straightAtoms expr = expr.toCore.atoms := by
  cases expr with
  | scalar scalar => cases scalar <;> rfl
  | move | construct => rfl

def checkStraightExprWithWork (policy : ArithmeticPolicy) (decls : Decls) (ctx : IndexedContext)
    (ty : Ty) (expr : StraightExpr) : Except Fault IndexedContext × Nat :=
  passWork (requireStraightTypeWithWork decls ctx ty expr) fun _ =>
    passWork (readAtomsWithWork decls ctx 0 (straightAtoms expr)) fun next =>
      let permits := permitsStraightWithWork policy ctx expr
      (if permits.1 then .ok next else .error (.operation, .additionOverflowUnproven), permits.2)

theorem checkStraightExprWithWork_result (policy : ArithmeticPolicy) (decls : Decls)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) :
    (checkStraightExprWithWork policy decls ctx ty expr).1 =
      checkStmtExprWith policy decls ctx ty expr.toCore := by
  simp [checkStraightExprWithWork, passWork_result, straightAtoms_result,
    requireStraightTypeWithWork_result, readAtomsWithWork_result, permitsStraightWithWork_result,
    checkStmtExprWith, Bind.bind]


open StageInterface (StraightBinding StraightEnd)

private def checkNamedBindingWithWork (policy : ArithmeticPolicy) (decls : Decls) (ctx : IndexedContext)
    (x : Var) (ty : Ty) (expr : StraightExpr) : Except Fault IndexedContext × Nat :=
  let found := ctx.lookupWithWork x
  if found.1.isSome then (.error (.binder, .duplicateBinding x), found.2 + 1)
  else
    let checked := checkStraightExprWithWork policy decls ctx ty expr
    let head := (checked.1, found.2 + checked.2 + 1)
    passWork head fun next =>
      let value := knownStraightExprWithWork ctx expr
      let fields := knownStraightFieldsWithWork ctx expr
      let bound := next.bindWithWork x
        { ty := ty, live := true, used := false, known := value.1, kfields := fields.1 }
      (.ok bound.1, value.2 + fields.2 + bound.2 + 1)

private theorem checkNamedBindingWithWork_result (policy : ArithmeticPolicy) (decls : Decls)
    (ctx : IndexedContext) (x : Var) (ty : Ty) (expr : StraightExpr) :
    (checkNamedBindingWithWork policy decls ctx x ty expr).1 =
      checkStmtWith policy decls ctx (.let_ (.name x) ty expr.toCore) := by
  simp only [checkNamedBindingWithWork, lookupWithWork_result, checkStmtWith]
  by_cases absent : ctx.lookup x = none <;>
    simp [absent, Option.isSome_iff_ne_none, passWork_result, checkStraightExprWithWork_result, knownStraightExprWithWork_result,
      knownStraightFieldsWithWork_result, bindWithWork_result, Bind.bind, Except.bind]

private def checkWildBindingWithWork (policy : ArithmeticPolicy) (decls : Decls) (ctx : IndexedContext)
    (ty : Ty) (expr : StraightExpr) : Except Fault IndexedContext × Nat :=
  passWork (checkStraightExprWithWork policy decls ctx ty expr) fun next =>
    let copy := ty.isCopyWithWork decls
    (if copy.1 then .ok next else .error (.binder, .discardLinear ty), copy.2 + 1)

private theorem checkWildBindingWithWork_result (policy : ArithmeticPolicy) (decls : Decls)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) :
    (checkWildBindingWithWork policy decls ctx ty expr).1 =
      checkStmtWith policy decls ctx (.let_ .wild ty expr.toCore) := by
  simp [checkWildBindingWithWork, passWork_result, checkStraightExprWithWork_result,
    Ty.isCopyWithWork_result, checkStmtWith, Bind.bind]

private def checkDestructureWithWork (policy : ArithmeticPolicy) (decls : Decls) (ctx : IndexedContext)
    (name : Name) (expr : StraightExpr) : Except Fault IndexedContext × Nat :=
  passWork (checkStraightExprWithWork policy decls ctx (.struct name) expr) fun next =>
    let found := findDeclWithWork name decls
    let result := match found.1 with
      | none => .error (.binder, .unknownStruct name)
      | some declaration =>
        match declaration.fields with
        | [] => .ok next
        | field :: _ => .error (.binder, .missingPatternField declaration.name field.1)
    (result, found.2 + 2)

private theorem checkDestructureWithWork_result (policy : ArithmeticPolicy) (decls : Decls)
    (ctx : IndexedContext) (name : Name) (expr : StraightExpr) :
    (checkDestructureWithWork policy decls ctx name expr).1 =
      checkStmtWith policy decls ctx (.letStruct name [] expr.toCore) := by
  simp only [checkDestructureWithWork, passWork_result, checkStraightExprWithWork_result,
    findDeclWithWork_result, checkStmtWith, Bind.bind]
  cases checkStmtExprWith policy decls ctx (.struct name) expr.toCore
  · rfl
  · cases found : findDecl decls name with
    | none => rfl
    | some declaration =>
      cases fields : declaration.fields <;>
        simp [Bind.bind, Except.bind, Except.mapError, checkPattern, checkPatternBinders, patNames,
          firstRepeated?, rejectFound, fields, Core.AList.lookup, bindPat]

def checkStraightBindingWithWork (policy : ArithmeticPolicy) (decls : Decls) (ctx : IndexedContext) :
    StraightBinding → Except Fault IndexedContext × Nat
  | .slice0 stmt => checkNamedBindingWithWork policy decls ctx stmt.x (.scalar (.int .u8)) (.scalar stmt.e)
  | .bind (.name x) ty expr => checkNamedBindingWithWork policy decls ctx x ty.toCore expr
  | .bind .wild ty expr => checkWildBindingWithWork policy decls ctx ty.toCore expr
  | .destructure name expr => checkDestructureWithWork policy decls ctx name expr

theorem checkStraightBindingWithWork_result (policy : ArithmeticPolicy) (decls : Decls)
    (ctx : IndexedContext) (binding : StraightBinding) :
    (checkStraightBindingWithWork policy decls ctx binding).1 =
      checkStmtWith policy decls ctx binding.toCore := by
  cases binding with
  | slice0 statement =>
    exact checkNamedBindingWithWork_result policy decls ctx statement.x (.scalar (.int .u8))
      (.scalar statement.e)
  | bind binder ty expr =>
    cases binder
    · exact checkNamedBindingWithWork_result policy decls ctx _ ty.toCore expr
    · exact checkWildBindingWithWork_result policy decls ctx ty.toCore expr
  | destructure name expr => exact checkDestructureWithWork_result policy decls ctx name expr

private def finishRowsWithWork (decls : Decls) (atReturn : Bool) :
    Ctx → Nat → Except Reason Unit × Nat
  | [], work => (.ok (), work)
  | (x, entry) :: rest, work =>
    let copy := if atReturn then entry.ty.isCopyWithWork decls else (true, 0)
    let spent := work + copy.2 + 1
    if atReturn && !copy.1 && entry.live then (.error (.liveLinearBinding x), spent)
    else if entry.used then finishRowsWithWork decls atReturn rest spent
    else (.error (.unusedBinding x), spent)

private theorem finishRowsWithWork_result (decls : Decls) (atReturn : Bool) (ctx : Ctx) (work : Nat) :
    (finishRowsWithWork decls atReturn ctx work).1 = finishChecks decls atReturn ctx := by
  induction ctx generalizing work with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨x, entry⟩ := row
    cases atReturn <;> cases used : entry.used <;> cases live : entry.live <;>
      cases copy : entry.ty.isCopy decls <;>
      simp [finishRowsWithWork, finishChecks, Ty.isCopyWithWork_result, used, live, copy, ih]

private def finishIndexedWithWork (decls : Decls) (atReturn : Bool) (ctx : IndexedContext) :
    Except Fault Unit × Nat :=
  let snapshot := ctx.snapshotWithWork
  passFault ((.operation, ·)) (finishRowsWithWork decls atReturn snapshot.1 snapshot.2)

private theorem finishIndexedWithWork_result (decls : Decls) (atReturn : Bool) (ctx : IndexedContext) :
    (finishIndexedWithWork decls atReturn ctx).1 =
      (finishChecks decls atReturn ctx.snapshot).mapError ((.operation, ·)) := by
  simp [finishIndexedWithWork, passFault, finishRowsWithWork_result, snapshot]

def checkStraightEndWithWork (decls : Decls) (ctx : IndexedContext) :
    StraightEnd → Except Fault Unit × Nat
  | .abort => finishIndexedWithWork decls false ctx
  | .ret atom _ =>
    passWork (requireStraightTypeWithWork decls ctx (.scalar (.int .u8)) (.scalar (.atom atom))) fun _ =>
      passWork (passFault ((.operand 0, ·)) (useAtomWithWork decls ctx atom.toCore)) fun next =>
        finishIndexedWithWork decls true next

theorem checkStraightEndWithWork_result (decls : Decls) (ctx : IndexedContext) (ending : StraightEnd)
    (site : Core.SiteId) :
    (checkStraightEndWithWork decls ctx ending).1 = checkEnd decls ctx (ending.toCore site) := by
  cases ending <;> simp [checkStraightEndWithWork, StraightEnd.toCore, passWork_result, passFault,
    requireStraightTypeWithWork_result, useAtomWithWork_result, finishIndexedWithWork_result,
    checkEnd, StraightExpr.toCore, Slice0.Expr.toCore, Bind.bind]

end ConcreteSpec.IndexedContext

namespace ConcreteSpec.IndexedContext
open Admission (Refusal Discharge)
open StageInterface (StraightBinding StraightEnd)

private structure PendingDischarge where
  position : Nat
  type : IntTy
  left : Atom
  right : Atom
  context : IndexedContext

private def PendingDischarge.materialize (item : PendingDischarge) : Discharge :=
  ⟨item.position, item.type, item.left, item.right, item.context.snapshot⟩

private def pendingDischarge (ctx : IndexedContext) (position : Nat) (policy : ArithmeticPolicy) :
    Stmt → Option PendingDischarge
  | .let_ _ (.scalar (.int ty)) (.add left right) =>
    match policy with
    | .runtime => none
    | .static => some ⟨position, ty, left, right, ctx⟩
  | _ => none

private theorem pendingDischarge_result (ctx : IndexedContext) (position : Nat)
    (policy : ArithmeticPolicy) (stmt : Stmt) :
    (pendingDischarge ctx position policy stmt).toList.map PendingDischarge.materialize =
      issueDischarge ctx position policy stmt := by
  cases stmt with
  | letStruct => cases policy <;> rfl
  | let_ _ ty expr =>
    cases ty with
    | struct => cases policy <;> rfl
    | scalar ty => cases ty <;> cases expr <;> cases policy <;> rfl

private def emitPendingWithWork : List PendingDischarge → List Discharge → Nat → List Discharge × Nat
  | [], emitted, work => (emitted, work)
  | item :: rest, emitted, work =>
    let snapshot := item.context.snapshotWithWork
    emitPendingWithWork rest
      (⟨item.position, item.type, item.left, item.right, snapshot.1⟩ :: emitted) (work + snapshot.2 + 1)

private theorem emitPendingWithWork_result (pending : List PendingDischarge)
    (emitted : List Discharge) (work : Nat) :
    (emitPendingWithWork pending emitted work).1 =
      (pending.map PendingDischarge.materialize).reverse ++ emitted := by
  induction pending generalizing emitted work with
  | nil => rfl
  | cons item rest ih =>
    simp only [emitPendingWithWork, ih, List.map_cons, List.reverse_cons, List.append_assoc,
      List.singleton_append, PendingDischarge.materialize, snapshot]

private def checkStraightRowsWithWork (policy : ArithmeticPolicy) (decls : Decls)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) :
    List α → IndexedContext → Nat → List PendingDischarge → Nat →
      Except Refusal (List Discharge) × Nat
  | [], ctx, position, pending, work =>
    let endingChecked := checkStraightEndWithWork decls ctx ending
    let spent := work + endingChecked.2 + 1
    match endingChecked.1 with
    | .error (locus, reason) => (.error (.atPosition position locus reason), spent)
    | .ok () =>
      let emitted := emitPendingWithWork pending [] spent
      (.ok emitted.1, emitted.2)
  | row :: rest, ctx, position, pending, work =>
    let binding := bindingOf row
    let checked := checkStraightBindingWithWork policy decls ctx binding
    let spent := work + checked.2 + 1
    match checked.1 with
    | .error (locus, reason) => (.error (.atPosition position locus reason), spent)
    | .ok next =>
      let pending := match pendingDischarge ctx position policy binding.toCore with
        | some item => item :: pending
        | none => pending
      checkStraightRowsWithWork policy decls ending bindingOf rest next (position + 1) pending spent

private theorem checkStraightRowsWithWork_result (policy : ArithmeticPolicy) (decls : Decls)
    (ending : StraightEnd) (site : Core.SiteId) {α : Type} (bindingOf : α → StraightBinding)
    (rows : List α) (ctx : IndexedContext)
    (position : Nat) (pending : List PendingDischarge) (work : Nat) :
    (checkStraightRowsWithWork policy decls ending bindingOf rows ctx position pending work).1 =
      (checkCoreBodyWith policy decls ctx position (rows.map (StraightBinding.toCore ∘ bindingOf))
        (ending.toCore site)).map ((pending.map PendingDischarge.materialize).reverse ++ ·) := by
  induction rows generalizing ctx position pending work with
  | nil =>
    simp only [checkStraightRowsWithWork, checkStraightEndWithWork_result _ _ _ site, List.map_nil,
      checkCoreBodyWith]
    cases checkEnd decls ctx (ending.toCore site) with
    | error fault => cases fault; rfl
    | ok result =>
      cases result
      simp [emitPendingWithWork_result, Except.map]
  | cons row rest ih =>
    simp only [checkStraightRowsWithWork, checkStraightBindingWithWork_result, List.map_cons, Function.comp_apply,
      checkCoreBodyWith]
    cases checked : checkStmtWith policy decls ctx (bindingOf row).toCore with
    | error fault => cases fault; rfl
    | ok next =>
      simp only [ih]
      have pendingEq := pendingDischarge_result ctx position policy (bindingOf row).toCore
      rw [← pendingEq]
      cases checkCoreBodyWith policy decls next (position + 1) (rest.map (StraightBinding.toCore ∘ bindingOf))
          (ending.toCore site) with
      | error => rfl
      | ok tail =>
        cases pendingDischarge ctx position policy (bindingOf row).toCore <;>
          simp [Except.map, List.reverse_cons, List.append_assoc]

def checkStraightBodyWithWork (policy : ArithmeticPolicy) (decls : Decls)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α) :
    Except Refusal (List Discharge) × Nat :=
  checkStraightRowsWithWork policy decls ending bindingOf rows .empty 0 [] 0

theorem checkStraightBodyWithWork_result (policy : ArithmeticPolicy) (decls : Decls)
    (ending : StraightEnd) (site : Core.SiteId) {α : Type} (bindingOf : α → StraightBinding) (rows : List α) :
    (checkStraightBodyWithWork policy decls ending bindingOf rows).1 =
      checkCoreBodyWith policy decls .empty 0 (rows.map (StraightBinding.toCore ∘ bindingOf)) (ending.toCore site) := by
  have result := checkStraightRowsWithWork_result policy decls ending site bindingOf rows .empty 0 [] 0
  simp only [List.map_nil, List.reverse_nil, List.nil_append, checkStraightBodyWithWork] at result ⊢
  rw [result]
  cases checkCoreBodyWith policy decls .empty 0 (rows.map (StraightBinding.toCore ∘ bindingOf))
      (ending.toCore site) <;> rfl

private theorem dischargeCount_rows (policy : ArithmeticPolicy) (decls : Decls)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding)
    (rows : List α) (ctx : IndexedContext) (position : Nat) (pending : List PendingDischarge)
    (work : Nat) {discharges : List Discharge}
    (ran : (checkStraightRowsWithWork policy decls ending bindingOf rows ctx position pending work).1 =
      .ok discharges) :
    discharges.length ≤ pending.length + rows.length := by
  induction rows generalizing ctx position pending work with
  | nil =>
    simp only [checkStraightRowsWithWork] at ran
    split at ran
    · contradiction
    · simp only [Except.ok.injEq, emitPendingWithWork_result, List.append_nil] at ran
      subst discharges
      simp
  | cons row rest ih =>
    simp only [checkStraightRowsWithWork] at ran
    split at ran
    · contradiction
    · have count := ih _ _ _ _ ran
      cases issued : pendingDischarge ctx position policy (bindingOf row).toCore <;>
        simp [issued] at count ⊢ <;> omega

theorem checkStraightBodyWithWork_dischargeCount (policy : ArithmeticPolicy) (decls : Decls)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α)
    {discharges : List Discharge}
    (ran : (checkStraightBodyWithWork policy decls ending bindingOf rows).1 = .ok discharges) :
    discharges.length ≤ rows.length := by
  simpa only [List.length_nil, Nat.zero_add] using
    dischargeCount_rows policy decls ending bindingOf rows .empty 0 [] 0 ran

end ConcreteSpec.IndexedContext

namespace ConcreteSpec.StageInterface
open Admission (Discharge Refusal)
open IndexedContext

private def convertDeclsFromWithWork :
    List (Name × Surface0.Span) → Decls → Nat → Decls × Nat
  | [], out, work => (out.reverse, work)
  | (name, _) :: rest, out, work =>
    convertDeclsFromWithWork rest (⟨name, false, []⟩ :: out) (work + 8)

private theorem convertDeclsFromWithWork_result (rows : List (Name × Surface0.Span))
    (out : Decls) (work : Nat) :
    (convertDeclsFromWithWork rows out work).1 =
      out.reverse ++ rows.map (fun row => ⟨row.1, false, []⟩) := by
  induction rows generalizing out work with
  | nil => simp [convertDeclsFromWithWork]
  | cons row rest ih =>
    cases row
    simp [convertDeclsFromWithWork, ih, List.reverse_cons, List.append_assoc]

private theorem convertDeclsFromWithWork_cost (rows : List (Name × Surface0.Span))
    (out : Decls) (work : Nat) :
    (convertDeclsFromWithWork rows out work).2 = work + 8 * rows.length := by
  induction rows generalizing out work with
  | nil => simp [convertDeclsFromWithWork]
  | cons row rest ih =>
    cases row
    simp only [convertDeclsFromWithWork, ih, List.length_cons]
    omega

/-- The bridge carries only scalar and empty nominal expressions. The measured
checker consumes that shape directly and keeps the same declaration priority. -/
def AdmissionView.checkIndexedWithWork (view : AdmissionView) (policy : ArithmeticPolicy) :
    Except Refusal (List Admission.Discharge) × Nat :=
  let located := view.locatedWithWork
  let converted := convertDeclsFromWithWork located.1.declarations [] 0
  let validated := checkDeclsWithWork converted.1
  let work := located.2 + converted.2 + validated.2 + 1
  match validated.1 with
  | .error refusal => (.error refusal, work)
  | .ok () =>
    let result := checkStraightBodyWithWork policy converted.1 located.1.ending
      LocatedStraightBinding.statement located.1.bindings
    (result.1, work + result.2)

private theorem coreProgram_shape (view : AdmissionView) :
    view.program =
      ⟨view.located.declarations.map (fun row => ⟨row.1, false, []⟩),
       view.located.bindings.map (StraightBinding.toCore ∘ LocatedStraightBinding.statement),
       view.located.ending.toCore ⟨view.located.bindings.length⟩⟩ := by
  cases view with
  | zero =>
    simp [AdmissionView.program, AdmissionView.located, EarlyProgram.eraseLocations, Slice0.toCore,
      List.map_map, Function.comp_def, StraightEnd.toCore, StraightBinding.toCore]
  | one p =>
    cases ending : p.ending <;>
      simp [AdmissionView.program, AdmissionView.located, StraightProgram.decls, StraightEnd.toCore,
        List.map_map, Function.comp_def, ending]

theorem AdmissionView.checkIndexedWithWork_result (view : AdmissionView) (policy : ArithmeticPolicy) :
    (view.checkIndexedWithWork policy).1 = checkProgramIndexed policy view.program := by
  simp only [checkIndexedWithWork, locatedWithWork_result, convertDeclsFromWithWork_result,
    List.reverse_nil, List.nil_append, checkStraightBodyWithWork_result _ _ _ ⟨view.located.bindings.length⟩,
    ← checkDecls.eq_1, checkProgramIndexed, coreProgram_shape]
  cases checkDecls (view.located.declarations.map (fun row => ⟨row.1, false, []⟩)) with
  | error => rfl
  | ok u => cases u; rfl

end ConcreteSpec.StageInterface
