import ConcreteSpec.StageInterface

namespace ConcreteSpec

/-- Reserve the full byte widths for a nominal comparison, even when it
can tell the names apart before reading every byte. -/
def nominalComparisonWork (left right : Name) : Nat :=
  left.text.utf8ByteSize + right.text.utf8ByteSize + 1

/-- The registered straight-line fragment declares only empty non-Copy
structs. Retain the novelty check's index for all subsequent lookups. -/
structure StraightDeclIndex where
  rows : Decls
  table : NameTrie Unit
  represents : table.Represents (rows.map StructDecl.name)
  emptyLinear : ∀ d ∈ rows, d.copy = false ∧ d.fields = []

instance : Coe StraightDeclIndex Decls := ⟨StraightDeclIndex.rows⟩

def findDeclWithWork (name : Name) (index : StraightDeclIndex) : Option StructDecl × Nat :=
  let found := NameTrie.lookupName name index.table
  (found.result.map (fun _ => ⟨name, false, []⟩), found.cost)

theorem findDeclWithWork_result (decls : StraightDeclIndex) (name : Name) :
    (findDeclWithWork name decls).1 = findDecl decls name := by
  have member : (findDecl decls name).isSome = true ↔ name ∈ decls.rows.map StructDecl.name := by
    change ((findDecl decls name).isSome : Prop) ↔ _
    rw [findDecl, List.find?_isSome, List.mem_map]
    simp only [beq_iff_eq]
  have valid := decls.represents name
  cases query : findDecl decls name with
  | none =>
    have absent : name ∉ decls.rows.map StructDecl.name := fun present => by
      have impossible := member.mpr present
      simp [query] at impossible
    simp only [findDeclWithWork, NameTrie.lookupName_result]
    cases key : (NameTrie.lookup (NameTrie.key name) decls.table).1 with
    | none => rfl
    | some hit => simp [key, absent] at valid
  | some hit =>
    have present := member.mp (by simp [query])
    have selected : decls.rows.find? (fun d => d.name == name) = some hit := query
    have equal : (hit.name == name) = true := List.find?_some (p := fun d : StructDecl => d.name == name) selected
    have eq := eq_of_beq equal
    obtain ⟨copy, fields⟩ := decls.emptyLinear hit (List.mem_of_find?_eq_some query)
    have exactRow : hit = ⟨name, false, []⟩ := by cases hit; simp_all
    simp only [findDeclWithWork, NameTrie.lookupName_result]
    cases key : (NameTrie.lookup (NameTrie.key name) decls.table).1 with
    | none => simp [key, present] at valid
    | some _ => simpa only [key, Option.map_some, Option.some.injEq] using exactRow.symm

theorem findDeclWithWork_bound (decls : StraightDeclIndex) (name : Name) :
    (findDeclWithWork name decls).2 ≤ 33 * name.text.utf8ByteSize + 1 := by
  have nodes := NameTrie.lookup_work_le (NameTrie.key name) decls.table
  rw [NameTrie.key_length] at nodes
  simp only [findDeclWithWork, NameTrie.lookupName_cost]
  omega

def Ty.isCopyWithWork (decls : StraightDeclIndex) : Ty → Bool × Nat
  | .scalar _ => (true, 1)
  | .struct name =>
    let found := findDeclWithWork name decls
    ((found.1.map (·.copy)).getD false, found.2 + 1)

theorem Ty.isCopyWithWork_result (decls : StraightDeclIndex) (ty : Ty) :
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
  let result := match found.result.map Entry.ty with
    | some ty => .ok ty
    | none => .error (.unbound x)
  (result, found.cost + 1)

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

private def useBindingWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) (x : Var) (moved : Bool) :
    Except Reason IndexedContext × Nat :=
  let found := ctx.lookupWithWork x
  match found.result with
  | none => (.error (.unknownBinding x), found.cost + 1)
  | some entry =>
    if entry.live then
      let copy := entry.ty.isCopyWithWork decls
      let work := found.cost + copy.2 + 2
      if copy.1 == moved then
        (.error (if moved then .moveOfCopy x else .copyOfLinear x), work)
      else
        let next := ctx.markWithWork x moved entry
        (.ok next.result, work + next.cost)
    else (.error (.movedBinding x), found.cost + 2)

def useAtomWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) : Atom → Except Reason IndexedContext × Nat
  | .int _ _ | .bool _ => (.ok ctx, 1)
  | .copy x => useBindingWithWork decls ctx x false
  | .move x => useBindingWithWork decls ctx x true

theorem useAtomWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext) (atom : Atom) :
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

private def readAtomsFromWithWork (decls : StraightDeclIndex) :
    IndexedContext → Nat → List Atom → Nat → Except Fault IndexedContext × Nat
  | ctx, _, [], work => (.ok ctx, work)
  | ctx, slot, atom :: rest, work =>
    let checked := useAtomWithWork decls ctx atom
    match checked.1 with
    | .error reason => (.error (.operand slot, reason), work + checked.2 + 1)
    | .ok next => readAtomsFromWithWork decls next (slot + 1) rest (work + checked.2 + 1)

def readAtomsWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) (slot : Nat) (atoms : List Atom) :
    Except Fault IndexedContext × Nat :=
  readAtomsFromWithWork decls ctx slot atoms 0

private theorem readAtomsFromWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext)
    (slot : Nat) (atoms : List Atom) (work : Nat) :
    (readAtomsFromWithWork decls ctx slot atoms work).1 = readAtoms decls ctx slot atoms := by
  induction atoms generalizing ctx slot work with
  | nil => rfl
  | cons atom rest ih =>
    simp only [readAtomsFromWithWork, useAtomWithWork_result, readAtoms]
    cases useAtom decls ctx atom <;> simp [ih]

theorem readAtomsWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext) (slot : Nat) (atoms : List Atom) :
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

private def inferConstructWithWork (decls : StraightDeclIndex) (name : Name) : Except Fault Ty × Nat :=
  let found := findDeclWithWork name decls
  let result :=
    match found.1 with
    | none => .error (.constructorName, .unknownStruct name)
    | some d =>
      match d.fields with
      | [] => .ok (.struct name)
      | field :: _ => .error (.operation, .missingStructField d.name field.1)
  (result, found.2 + 2)

private theorem inferConstructWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext) (name : Name) :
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

def inferStraightExprWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) :
    StraightExpr → Except Fault Ty × Nat
  | .scalar (.atom atom) => inferStraightAtomWithWork ctx atom.toCore
  | .scalar (.add left right) => inferStraightAddWithWork ctx left.toCore right.toCore
  | .move x => inferStraightAtomWithWork ctx (.move x)
  | .construct name => inferConstructWithWork decls name

theorem inferStraightExprWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext) (expr : StraightExpr) :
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
    (found.result.bind Entry.known, found.cost + 1)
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
  ((found.result.map Entry.kfields).getD [], found.cost + 1)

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
    let result := match found.result with
      | some entry => match entry.ty, entry.known with
        | .scalar (.int ty), some (.int _ n) => some (ty, n, n)
        | .scalar (.int ty), _ => some (ty, ty.min, ty.max)
        | _, _ => none
      | none => none
    (result, found.cost + 1)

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

def requireStraightTypeWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) (expected : Ty)
    (expr : StraightExpr) : Except Fault Unit × Nat :=
  passWork (inferStraightExprWithWork decls ctx expr) fun actual =>
    (if actual = expected then .ok ()
      else .error (expr.toCore.resultLocus, .expressionType expected actual),
      tyComparisonWork actual expected)

theorem requireStraightTypeWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext) (expected : Ty)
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

def checkStraightExprWithWork (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext)
    (ty : Ty) (expr : StraightExpr) : Except Fault IndexedContext × Nat :=
  passWork (requireStraightTypeWithWork decls ctx ty expr) fun _ =>
    passWork (readAtomsWithWork decls ctx 0 (straightAtoms expr)) fun next =>
      let permits := permitsStraightWithWork policy ctx expr
      (if permits.1 then .ok next else .error (.operation, .additionOverflowUnproven), permits.2)

theorem checkStraightExprWithWork_result (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) :
    (checkStraightExprWithWork policy decls ctx ty expr).1 =
      checkStmtExprWith policy decls ctx ty expr.toCore := by
  simp [checkStraightExprWithWork, passWork_result, straightAtoms_result,
    requireStraightTypeWithWork_result, readAtomsWithWork_result, permitsStraightWithWork_result,
    checkStmtExprWith, Bind.bind]


open StageInterface (StraightBinding StraightEnd)

private def checkNamedBindingWithWork (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext)
    (x : Var) (ty : Ty) (expr : StraightExpr) : Except Fault IndexedContext × Nat :=
  let found := ctx.lookupWithWork x
  if found.result.isSome then (.error (.binder, .duplicateBinding x), found.cost + 1)
  else
    let checked := checkStraightExprWithWork policy decls ctx ty expr
    let head := (checked.1, found.cost + checked.2 + 1)
    passWork head fun next =>
      let value := knownStraightExprWithWork ctx expr
      let fields := knownStraightFieldsWithWork ctx expr
      let bound := next.bindWithWork x
        { ty := ty, live := true, used := false, known := value.1, kfields := fields.1 }
      (.ok bound.result, value.2 + fields.2 + bound.cost + 1)

private theorem checkNamedBindingWithWork_result (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (x : Var) (ty : Ty) (expr : StraightExpr) :
    (checkNamedBindingWithWork policy decls ctx x ty expr).1 =
      checkStmtWith policy decls ctx (.let_ (.name x) ty expr.toCore) := by
  simp only [checkNamedBindingWithWork, lookupWithWork_result, checkStmtWith]
  by_cases absent : ctx.lookup x = none <;>
    simp [absent, Option.isSome_iff_ne_none, passWork_result, checkStraightExprWithWork_result, knownStraightExprWithWork_result,
      knownStraightFieldsWithWork_result, bindWithWork_result, Bind.bind, Except.bind]

private def checkWildBindingWithWork (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext)
    (ty : Ty) (expr : StraightExpr) : Except Fault IndexedContext × Nat :=
  passWork (checkStraightExprWithWork policy decls ctx ty expr) fun next =>
    let copy := ty.isCopyWithWork decls
    (if copy.1 then .ok next else .error (.binder, .discardLinear ty), copy.2 + 1)

private theorem checkWildBindingWithWork_result (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) :
    (checkWildBindingWithWork policy decls ctx ty expr).1 =
      checkStmtWith policy decls ctx (.let_ .wild ty expr.toCore) := by
  simp [checkWildBindingWithWork, passWork_result, checkStraightExprWithWork_result,
    Ty.isCopyWithWork_result, checkStmtWith, Bind.bind]

private def checkDestructureWithWork (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext)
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

private theorem checkDestructureWithWork_result (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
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

def checkStraightBindingWithWork (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext) :
    StraightBinding → Except Fault IndexedContext × Nat
  | .slice0 stmt => checkNamedBindingWithWork policy decls ctx stmt.x (.scalar (.int .u8)) (.scalar stmt.e)
  | .bind (.name x) ty expr => checkNamedBindingWithWork policy decls ctx x ty.toCore expr
  | .bind .wild ty expr => checkWildBindingWithWork policy decls ctx ty.toCore expr
  | .destructure name expr => checkDestructureWithWork policy decls ctx name expr

theorem checkStraightBindingWithWork_result (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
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

private def finishRowsWithWork (decls : StraightDeclIndex) (atReturn : Bool) :
    Ctx → Nat → Except Reason Unit × Nat
  | [], work => (.ok (), work)
  | (x, entry) :: rest, work =>
    let copy := if atReturn then entry.ty.isCopyWithWork decls else (true, 0)
    let spent := work + copy.2 + 1
    if atReturn && !copy.1 && entry.live then (.error (.liveLinearBinding x), spent)
    else if entry.used then finishRowsWithWork decls atReturn rest spent
    else (.error (.unusedBinding x), spent)

private theorem finishRowsWithWork_result (decls : StraightDeclIndex) (atReturn : Bool) (ctx : Ctx) (work : Nat) :
    (finishRowsWithWork decls atReturn ctx work).1 = finishChecks decls atReturn ctx := by
  induction ctx generalizing work with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨x, entry⟩ := row
    cases atReturn <;> cases used : entry.used <;> cases live : entry.live <;>
      cases copy : entry.ty.isCopy decls <;>
      simp [finishRowsWithWork, finishChecks, Ty.isCopyWithWork_result, used, live, copy, ih]

private def finishIndexedWithWork (decls : StraightDeclIndex) (atReturn : Bool) (ctx : IndexedContext) :
    Except Fault Unit × Nat :=
  let snapshot := ctx.snapshotWithWork
  passFault ((.operation, ·)) (finishRowsWithWork decls atReturn snapshot.result snapshot.cost)

private theorem finishIndexedWithWork_result (decls : StraightDeclIndex) (atReturn : Bool) (ctx : IndexedContext) :
    (finishIndexedWithWork decls atReturn ctx).1 =
      (finishChecks decls atReturn ctx.snapshot).mapError ((.operation, ·)) := by
  simp [finishIndexedWithWork, passFault, finishRowsWithWork_result, snapshot]

def checkStraightEndWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) :
    StraightEnd → Except Fault Unit × Nat
  | .abort => finishIndexedWithWork decls false ctx
  | .ret atom _ =>
    passWork (requireStraightTypeWithWork decls ctx (.scalar (.int .u8)) (.scalar (.atom atom))) fun _ =>
      passWork (passFault ((.operand 0, ·)) (useAtomWithWork decls ctx atom.toCore)) fun next =>
        finishIndexedWithWork decls true next

theorem checkStraightEndWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext) (ending : StraightEnd)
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

private def PendingDischarge.toDischarge (item : PendingDischarge) : Discharge :=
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
    (pendingDischarge ctx position policy stmt).toList.map PendingDischarge.toDischarge =
      issueDischarge ctx position policy stmt := by
  cases stmt with
  | letStruct => cases policy <;> rfl
  | let_ _ ty expr =>
    cases ty with
    | struct => cases policy <;> rfl
    | scalar ty => cases ty <;> cases expr <;> cases policy <;> rfl

private def emitPendingWithWork {β : Type} (emit : PendingDischarge → WorkM β) :
    List PendingDischarge → WorkM (List β) → WorkM (List β)
  | [], emitted => emitted
  | item :: rest, emitted =>
    let next := emitted.bind fun rows =>
      (emit item).bind fun row =>
        (WorkM.charge 1).bind fun _ => pure (row :: rows)
    emitPendingWithWork emit rest next

private theorem emitPendingWithWork_result {β : Type} (emit : PendingDischarge → WorkM β)
    (pending : List PendingDischarge) (emitted : WorkM (List β)) :
    (emitPendingWithWork emit pending emitted).result =
      (pending.map (fun item => (emit item).result)).reverse ++ emitted.result := by
  induction pending generalizing emitted with
  | nil => rfl
  | cons item rest ih =>
    simp only [emitPendingWithWork, ih, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure,
      List.map_cons, List.reverse_cons, List.append_assoc, List.singleton_append]

private def checkStraightRowsWithWork {β : Type} (emit : PendingDischarge → WorkM β)
    (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) :
    List α → IndexedContext → Nat → List PendingDischarge → WorkM Unit →
      WorkM (Except Refusal (List β))
  | [], ctx, position, pending, work =>
    let checked := work.bind fun _ => WorkM.account (checkStraightEndWithWork decls ctx ending)
    let spent := checked.bind fun _ => WorkM.charge 1
    match checked.result with
    | .error (locus, reason) => spent.bind fun _ => pure (.error (.atPosition position locus reason))
    | .ok () =>
      let emitted := emitPendingWithWork emit pending (spent.bind fun _ => pure [])
      emitted.bind fun rows => pure (.ok rows)
  | row :: rest, ctx, position, pending, work =>
    let binding := bindingOf row
    let checked := work.bind fun _ =>
      WorkM.account (checkStraightBindingWithWork policy decls ctx binding)
    let spent := checked.bind fun _ => WorkM.charge 1
    match checked.result with
    | .error (locus, reason) => spent.bind fun _ => pure (.error (.atPosition position locus reason))
    | .ok next =>
      let pending := match pendingDischarge ctx position policy binding.toCore with
        | some item => item :: pending
        | none => pending
      checkStraightRowsWithWork emit policy decls ending bindingOf rest next (position + 1) pending spent

private theorem checkStraightRowsWithWork_result {β : Type} (emit : PendingDischarge → WorkM β)
    (project : Discharge → β) (projects : ∀ row, (emit row).result = project row.toDischarge) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) (site : Core.SiteId) {α : Type} (bindingOf : α → StraightBinding)
    (rows : List α) (ctx : IndexedContext)
    (position : Nat) (pending : List PendingDischarge) (work : WorkM Unit) :
    (checkStraightRowsWithWork emit policy decls ending bindingOf rows ctx position pending work).result =
      (checkCoreBodyWith policy decls ctx position (rows.map (StraightBinding.toCore ∘ bindingOf))
        (ending.toCore site)).map (fun rows =>
          (pending.map (fun item => (emit item).result)).reverse ++ rows.map project) := by
  induction rows generalizing ctx position pending work with
  | nil =>
    simp only [checkStraightRowsWithWork, WorkM.bind, WorkM.charge, WorkM.account, Pure.pure, WorkM.pure, checkStraightEndWithWork_result _ _ _ site, List.map_nil,
      checkCoreBodyWith]
    cases checkEnd decls ctx (ending.toCore site) with
    | error fault => cases fault; rfl
    | ok result =>
      cases result
      simp [emitPendingWithWork_result, Except.map]
  | cons row rest ih =>
    simp only [checkStraightRowsWithWork, WorkM.bind, WorkM.charge, WorkM.account, Pure.pure, WorkM.pure, checkStraightBindingWithWork_result, List.map_cons, Function.comp_apply,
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
          simp [Except.map, List.reverse_cons, List.append_assoc, projects]

def checkStraightBodyWithWork {β : Type} (emit : PendingDischarge → WorkM β) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α) :
    WorkM (Except Refusal (List β)) :=
  checkStraightRowsWithWork emit policy decls ending bindingOf rows .empty 0 [] (pure ())

theorem checkStraightBodyWithWork_result {β : Type} (emit : PendingDischarge → WorkM β)
    (project : Discharge → β) (projects : ∀ row, (emit row).result = project row.toDischarge) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) (site : Core.SiteId) {α : Type} (bindingOf : α → StraightBinding) (rows : List α) :
    (checkStraightBodyWithWork emit policy decls ending bindingOf rows).result =
      (checkCoreBodyWith policy decls .empty 0
        (rows.map (StraightBinding.toCore ∘ bindingOf)) (ending.toCore site)).map (List.map project) := by
  have result := checkStraightRowsWithWork_result emit project projects policy decls ending site bindingOf rows .empty 0 [] (pure ())
  simp only [List.map_nil, List.reverse_nil, List.nil_append, checkStraightBodyWithWork] at result ⊢
  rw [result]

private theorem dischargeCount_rows {β : Type} (emit : PendingDischarge → WorkM β) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding)
    (rows : List α) (ctx : IndexedContext) (position : Nat) (pending : List PendingDischarge)
    (work : WorkM Unit) {discharges : List β}
    (ran : (checkStraightRowsWithWork emit policy decls ending bindingOf rows ctx position pending work).result =
      .ok discharges) :
    discharges.length ≤ pending.length + rows.length := by
  induction rows generalizing ctx position pending work with
  | nil =>
    simp only [checkStraightRowsWithWork, WorkM.bind, WorkM.charge, WorkM.account, Pure.pure, WorkM.pure] at ran
    split at ran
    · contradiction
    · simp only [Except.ok.injEq, emitPendingWithWork_result, List.append_nil] at ran
      subst discharges
      simp
  | cons row rest ih =>
    simp only [checkStraightRowsWithWork, WorkM.bind, WorkM.charge, WorkM.account, Pure.pure, WorkM.pure] at ran
    split at ran
    · contradiction
    · have count := ih _ _ _ _ ran
      cases issued : pendingDischarge ctx position policy (bindingOf row).toCore <;>
        simp [issued] at count ⊢ <;> omega

theorem checkStraightBodyWithWork_dischargeCount {β : Type} (emit : PendingDischarge → WorkM β) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α)
    {discharges : List β}
    (ran : (checkStraightBodyWithWork emit policy decls ending bindingOf rows).result = .ok discharges) :
    discharges.length ≤ rows.length := by
  simpa only [List.length_nil, Nat.zero_add] using
    dischargeCount_rows emit policy decls ending bindingOf rows .empty 0 [] (pure ()) ran

end ConcreteSpec.IndexedContext

namespace ConcreteSpec
open Core (AList)
open StageInterface (StraightBinding StraightEnd StraightExpr StraightType LocatedStraightBinding)

private def variableWidth (x : Var) : Nat := (x.id + 1).log2 + 1

private def scalarAtomWidth : Slice0.Atom → Nat
  | .lit value => value.log2 + 1
  | .var x => variableWidth x

private def scalarExpressionSize : Slice0.Expr → Nat
  | .atom atom => 1 + scalarAtomWidth atom
  | .add left right => 1 + scalarAtomWidth left + scalarAtomWidth right

private def straightExpressionSize : StraightExpr → Nat
  | .scalar e => scalarExpressionSize e
  | .move x => 1 + variableWidth x
  | .construct name => 1 + name.text.utf8ByteSize

private def Binder.workSize : Binder → Nat
  | .name x => variableWidth x
  | .wild => 1

private def StageInterface.StraightType.workSize : StraightType → Nat
  | .u8 => 1
  | .nominal name => 1 + name.text.utf8ByteSize

private def straightBindingSize : StraightBinding → Nat
  | .slice0 stmt => 1 + variableWidth stmt.x + scalarExpressionSize stmt.e
  | .bind binder ty expr => 1 + binder.workSize + ty.workSize + straightExpressionSize expr
  | .destructure name expr => 1 + name.text.utf8ByteSize + straightExpressionSize expr

private def straightEndSize : StraightEnd → Nat
  | .ret atom _ => 1 + scalarAtomWidth atom
  | .abort => 1

private def nameTotal (decls : Decls) : Nat :=
  (decls.map fun declaration => 1 + declaration.name.text.utf8ByteSize).sum

private def bodyTotal (rows : List StraightBinding) : Nat :=
  (rows.map straightBindingSize).sum

private def straightWorkSize (decls : Decls) (rows : List StraightBinding) (ending : StraightEnd) : Nat :=
  16 + nameTotal decls + bodyTotal rows + straightEndSize ending

private def indexWidthBudget (size : Nat) : Nat :=
  64 * size * (size.log2 + 2)

private theorem key_index_budget (x : Var) (size : Nat) (fits : variableWidth x ≤ size) :
    IndexedContext.keyBudget x ≤ indexWidthBudget size + 4 * size + 1 := by
  let width := (x.id + 1).log2
  have widthFit : width + 1 ≤ size := fits
  have depth : width.log2 ≤ size.log2 := by
    by_cases zero : width = 0
    · simp [zero]
    · exact (Nat.le_log2 (by omega : size ≠ 0)).2
        (Nat.le_trans (Nat.log2_self_le zero) (by omega))
  have scaled := Nat.mul_le_mul (Nat.mul_le_mul_left 64 (show width ≤ size by omega))
    (Nat.add_le_add_right depth 2)
  have budget := IndexedContext.keyBudget_work_le x
  change IndexedContext.keyBudget x ≤ 64 * width * (width.log2 + 2) + 4 * (width + 1) + 1 at budget
  unfold indexWidthBudget
  omega

private theorem lookup_index_budget (ctx : IndexedContext) (x : Var) (size : Nat)
    (fits : variableWidth x ≤ size) :
    (ctx.lookupWithWork x).cost ≤ indexWidthBudget size + 6 * size := by
  have charged := IndexedContext.lookupWithWork_bound ctx x
  have key := key_index_budget x size fits
  have len := IndexedContext.key_length x
  have width : (x.id + 1).log2 + 1 ≤ size := fits
  omega

private theorem bind_index_budget (ctx : IndexedContext) (x : Var) (entry : Entry) (size : Nat)
    (fits : variableWidth x ≤ size) :
    (ctx.bindWithWork x entry).cost ≤ indexWidthBudget size + 8 * size := by
  have charged := IndexedContext.bindWithWork_cost ctx x entry
  have key := key_index_budget x size fits
  have len := IndexedContext.key_length x
  have width : (x.id + 1).log2 + 1 ≤ size := fits
  omega

end ConcreteSpec

namespace ConcreteSpec.StageInterface
open Admission (Discharge Refusal)
open IndexedContext

private def convertDeclarations (rows : List (Name × Surface0.Span)) : WorkM Decls :=
  convertCoreRows (fun row => ⟨row.1, false, []⟩) rows

private theorem convertDeclarations_result (rows : List (Name × Surface0.Span)) :
    (convertDeclarations rows).result = rows.map (fun row => ⟨row.1, false, []⟩) :=
  convertCoreRows_result _ _

private theorem convertDeclarations_cost (rows : List (Name × Surface0.Span)) :
    (convertDeclarations rows).cost = 8 * rows.length :=
  convertCoreRows_cost _ _

private def checkedDeclIndex (decls : Decls) : Except Refusal (NameTrie Unit) × Nat :=
  NameTrie.indexDeclarations StructDecl.name (fun index d => .duplicateStructName index d.name)
    checkDeclaration .empty 0 decls

private theorem checkedDeclIndex_represents (decls : Decls) {table : NameTrie Unit}
    (checked : (checkedDeclIndex decls).1 = .ok table) :
    table.Represents (decls.map StructDecl.name) := by
  have represented := NameTrie.indexDeclarations_represents StructDecl.name
    (fun i d => Refusal.duplicateStructName i d.name) checkDeclaration
    NameTrie.empty [] NameTrie.represents_empty 0 decls checked
  intro name
  simpa [List.map_reverse] using represented name

private theorem convertedDecls_emptyLinear (rows : List (Name × Surface0.Span)) :
    ∀ d ∈ (convertDeclarations rows).result, d.copy = false ∧ d.fields = [] := by
  rw [convertDeclarations_result]
  intro d included
  obtain ⟨row, _, rfl⟩ := List.mem_map.mp included
  exact ⟨rfl, rfl⟩

private def checkLocatedWork {β : Type} (emit : PendingDischarge → WorkM β)
    (located : StraightProgram) (policy : ArithmeticPolicy) : WorkM (Except Refusal (List β)) :=
  WorkM.bind (convertDeclarations located.declarations).attach fun ⟨declarations, converted⟩ =>
    WorkM.bind (WorkM.charge 1) fun _ =>
      let validated := checkedDeclIndex declarations
      WorkM.bind (WorkM.charge validated.2) fun _ =>
        match checked : validated.1 with
        | .error refusal => pure (.error refusal)
        | .ok table =>
          let index : StraightDeclIndex := ⟨declarations, table, checkedDeclIndex_represents _ checked,
            converted ▸ convertedDecls_emptyLinear located.declarations⟩
          checkStraightBodyWithWork emit policy index located.ending
            LocatedStraightBinding.statement located.bindings

private def checkViewWork {β : Type} (emit : PendingDischarge → WorkM β)
    (view : AdmissionView) (policy : ArithmeticPolicy) : WorkM (Except Refusal (List β)) :=
  WorkM.bind view.locatedWithWork fun located => checkLocatedWork emit located policy

private def projectPosition (row : PendingDischarge) : WorkM Nat :=
  pure row.position

private def projectDischarge (row : PendingDischarge) : WorkM Admission.Discharge := do
  let snapshot ← row.context.snapshotWithWork
  WorkM.charge 1
  pure ⟨row.position, row.type, row.left, row.right, snapshot⟩

/-- Positions are all the registered emission and static entries consume. -/
def AdmissionView.checkPositionsWithWork (view : AdmissionView) (policy : ArithmeticPolicy) :
    WorkM (Except Refusal (List Nat)) :=
  checkViewWork projectPosition view policy

/-- The proof-facing issuer uses the same traversal and projects full contexts. -/
def AdmissionView.checkIndexedWithWork (view : AdmissionView) (policy : ArithmeticPolicy) :
    Except Refusal (List Admission.Discharge) × Nat :=
  let checked := checkViewWork projectDischarge view policy
  (checked.result, checked.cost)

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

private theorem checkViewWork_result {β : Type} (emit : PendingDischarge → WorkM β)
    (project : Admission.Discharge → β) (projects : ∀ row, (emit row).result = project row.toDischarge)
    (view : AdmissionView) (policy : ArithmeticPolicy) :
    (checkViewWork emit view policy).result =
      (checkProgramIndexed policy view.program).map (List.map project) := by
  let rows := view.located.declarations
  let decls := (convertDeclarations rows).result
  have ref : checkDecls decls = ((checkedDeclIndex decls).1.map (fun _ => ())) := rfl
  simp only [checkViewWork, WorkM.bind, AdmissionView.locatedWithWork_result]
  change (checkLocatedWork emit view.located policy).result = _
  simp only [checkLocatedWork, WorkM.attach, WorkM.bind, WorkM.charge,
    checkProgramIndexed, coreProgram_shape]
  rw [← convertDeclarations_result, ref]
  dsimp only [decls, rows] at *
  split <;> simp_all only [Except.map, Pure.pure, WorkM.pure,
    checkStraightBodyWithWork_result emit project projects _ _ _ ⟨view.located.bindings.length⟩]

theorem AdmissionView.checkIndexedWithWork_result (view : AdmissionView) (policy : ArithmeticPolicy) :
    (view.checkIndexedWithWork policy).1 = checkProgramIndexed policy view.program := by
  change (checkViewWork projectDischarge view policy).result = _
  rw [checkViewWork_result projectDischarge id (fun _ => rfl)]
  cases checkProgramIndexed policy view.program <;> simp [Except.map]

theorem AdmissionView.checkPositionsWithWork_result (view : AdmissionView) (policy : ArithmeticPolicy) :
    (view.checkPositionsWithWork policy).result =
      (checkProgramIndexed policy view.program).map (List.map Admission.Discharge.position) :=
  checkViewWork_result projectPosition Admission.Discharge.position (fun _ => rfl) view policy

end ConcreteSpec.StageInterface

namespace ConcreteSpec.IndexedContext

open StageInterface (StraightExpr)

private def intWidth (value : Int) : Nat := value.natAbs.log2 + 1

private theorem intRangeWidth (ty : IntTy) (value : Int) (ok : ty.inRange value = true) :
    intWidth value ≤ 65 := by
  have lo : -(18446744073709551616 : Int) ≤ ty.min := by cases ty <;> decide
  have hi : ty.max < (18446744073709551616 : Int) := by cases ty <;> decide
  have bounds : ty.min ≤ value ∧ value ≤ ty.max := of_decide_eq_true ok
  have abs : value.natAbs < 36893488147419103232 := by omega
  by_cases zero : value.natAbs = 0
  · simp [intWidth, zero]
  · have small : value.natAbs.log2 < 65 := (Nat.log2_lt zero).mpr abs
    exact small

private def knownWidth (known : Option Scalar) : Nat :=
  match known with
  | some (.int _ value) => intWidth value
  | _ => 1

private def typeWidth : Ty → Nat
  | .scalar _ => 1
  | .struct name => name.text.utf8ByteSize + 1

private structure ContextSized (ctx : IndexedContext) (size : Nat) : Prop where
  count : ctx.order.length ≤ size
  keys : ∀ x ∈ ctx.order, variableWidth x ≤ size
  values : ∀ x entry, ctx.lookup x = some entry →
    typeWidth entry.ty ≤ size ∧ knownWidth entry.known ≤ size

private theorem ContextSized.empty (size : Nat) : ContextSized .empty size := by
  refine ⟨Nat.zero_le _, ?_, ?_⟩
  · simp [IndexedContext.empty]
  · intro x entry found
    rw [lookup_empty] at found
    contradiction

private theorem ContextSized.mark {ctx : IndexedContext} {size : Nat} (h : ContextSized ctx size)
    {x : Var} {entry : Entry} (found : ctx.lookup x = some entry) (moved : Bool) :
    ContextSized (ctx.mark x moved entry) size := by
  refine ⟨by simpa only [mark_order] using h.count, by simpa only [mark_order] using h.keys, ?_⟩
  intro q result looked
  rw [lookup_mark] at looked
  by_cases same : q = x
  · rw [ite_eq_left same] at looked
    cases looked
    exact h.values x entry found
  · rw [ite_eq_right same] at looked
    exact h.values q result looked

private theorem ContextSized.bind {ctx : IndexedContext} {size : Nat} (h : ContextSized ctx size)
    (room : ctx.order.length < size) {x : Var} {entry : Entry}
    (key : variableWidth x ≤ size) (fields : typeWidth entry.ty ≤ size ∧ knownWidth entry.known ≤ size) :
    ContextSized (ctx.bind x entry) size := by
  refine ⟨by simpa only [bind_order, List.length_cons] using Nat.succ_le_of_lt room, ?_, ?_⟩
  · intro q present
    rw [bind_order, List.mem_cons] at present
    rcases present with rfl | present
    · exact key
    · exact h.keys q present
  · intro q result looked
    rw [lookup_bind] at looked
    by_cases same : q = x
    · rw [ite_eq_left same] at looked
      cases looked
      exact fields
    · rw [ite_eq_right same] at looked
      exact h.values q result looked


private theorem knownStraight_width (ctx : IndexedContext) (size : Nat)
    (sized : ContextSized ctx size) (large : 65 ≤ size) (expr : StraightExpr)
    (fits : straightExpressionSize expr ≤ size) :
    knownWidth (knownStraightExprWithWork ctx expr).1 ≤ size := by
  rw [knownStraightExprWithWork_result]
  cases expr with
  | move | construct => exact Nat.le_trans (by decide : 1 ≤ 65) large
  | scalar scalar =>
    cases scalar with
    | atom atom =>
      cases atom with
      | lit value =>
        change value.log2 + 1 ≤ size
        change 1 + (value.log2 + 1) ≤ size at fits
        omega
      | var x =>
        simp only [StageInterface.StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore,
          knownExpr, knownAtom]
        cases found : ctx.lookup x with
        | none => exact Nat.le_trans (by decide : 1 ≤ 65) large
        | some entry => exact (sized.values x entry found).2
    | add left right =>
      simp only [StageInterface.StraightExpr.toCore, Slice0.Expr.toCore, knownExpr]
      split
      · split
        · rename_i lt a rt b _ _ admitted
          exact Nat.le_trans (intRangeWidth lt (a + b) admitted.2) large
        · exact Nat.le_trans (by decide : 1 ≤ 65) large
      · exact Nat.le_trans (by decide : 1 ≤ 65) large

private theorem useAtom_sized (decls : StraightDeclIndex) (ctx next : IndexedContext) (atom : Atom)
    (size : Nat) (sized : ContextSized ctx size)
    (ran : useAtom decls ctx atom = .ok next) : ContextSized next size ∧ next.order = ctx.order := by
  cases atom with
  | int | bool =>
    cases ran
    exact ⟨sized, rfl⟩
  | copy x | move x =>
    simp only [useAtom] at ran
    cases found : ctx.lookup x with
    | none => simp [found] at ran
    | some entry =>
      simp only [found] at ran
      split at ran
      · split at ran <;> try contradiction
        all_goals
          cases ran
          exact ⟨sized.mark found _, mark_order ctx x _ entry⟩
      · contradiction

private theorem readAtoms_sized (decls : StraightDeclIndex) (ctx next : IndexedContext) (slot : Nat)
    (atoms : List Atom) (size : Nat) (sized : ContextSized ctx size)
    (ran : readAtoms decls ctx slot atoms = .ok next) : ContextSized next size ∧ next.order = ctx.order := by
  induction atoms generalizing ctx slot with
  | nil =>
    cases ran
    exact ⟨sized, rfl⟩
  | cons atom rest ih =>
    simp only [readAtoms] at ran
    split at ran
    · rename_i intermediate checked
      obtain ⟨stillSized, same⟩ := useAtom_sized decls ctx intermediate atom size sized checked
      obtain ⟨done, order⟩ := ih intermediate (slot + 1) stillSized ran
      exact ⟨done, order.trans same⟩
    · contradiction

private theorem checkStraightExpr_sized (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (ty : Ty) (expr : StraightExpr) (size : Nat)
    (sized : ContextSized ctx size)
    (ran : (checkStraightExprWithWork policy decls ctx ty expr).1 = .ok next) :
    ContextSized next size ∧ next.order = ctx.order := by
  rw [checkStraightExprWithWork_result] at ran
  simp only [checkStmtExprWith, Bind.bind] at ran
  cases typed : requireExprType decls ctx ty expr.toCore with
  | error => simp [typed, Except.bind] at ran
  | ok success =>
    cases success
    simp only [typed, Except.bind] at ran
    cases reads : readAtoms decls ctx 0 expr.toCore.atoms with
    | error => simp [reads] at ran
    | ok intermediate =>
      simp only [reads] at ran
      split at ran
      · cases ran
        exact readAtoms_sized decls ctx next 0 expr.toCore.atoms size sized reads
      · contradiction


private def unitBudget (size : Nat) : Nat := indexWidthBudget size + 80 * size + 80

private theorem findDecl_unitBudget (decls : StraightDeclIndex) (name : Name) (size : Nat)
    (_declsFit : nameTotal decls ≤ size) (nameFit : name.text.utf8ByteSize + 1 ≤ size) :
    (findDeclWithWork name decls).2 ≤ unitBudget size := by
  have cost := findDeclWithWork_bound decls name
  unfold unitBudget
  omega

private theorem isCopy_unitBudget (decls : StraightDeclIndex) (ty : Ty) (size : Nat)
    (declsFit : nameTotal decls ≤ size) (tyFit : typeWidth ty ≤ size) :
    (ty.isCopyWithWork decls).2 ≤ unitBudget size + 1 := by
  cases ty with
  | scalar => simp [Ty.isCopyWithWork, unitBudget]
  | struct name =>
    exact Nat.succ_le_succ (findDecl_unitBudget decls name size declsFit tyFit)

private theorem snapshot_sized_budget (ctx : IndexedContext) (size : Nat)
    (sized : ContextSized ctx size) :
    ctx.snapshotWithWork.cost ≤ ctx.order.length * (unitBudget size + 2) := by
  apply Nat.le_trans (snapshotWithWork_bound ctx)
  have budget (rows : List Var) (fits : ∀ x ∈ rows, variableWidth x ≤ size) :
      snapshotBudget rows ≤ rows.length * (unitBudget size + 2) := by
    induction rows with
    | nil => simp [snapshotBudget]
    | cons x rest ih =>
      have width := fits x List.mem_cons_self
      have key := key_index_budget x size width
      have length := key_length x
      change (x.id + 1).log2 + 1 ≤ size at width
      have tail := ih (fun candidate included => fits candidate (List.mem_cons_of_mem _ included))
      simp only [snapshotBudget, List.length_cons, Nat.add_mul, Nat.one_mul]
      unfold unitBudget at *
      omega
  exact budget ctx.order sized.keys

private theorem lookup_unitBudget (ctx : IndexedContext) (x : Var) (size : Nat)
    (fits : variableWidth x ≤ size) :
    (ctx.lookupWithWork x).cost ≤ unitBudget size := by
  have work := lookup_index_budget ctx x size fits
  unfold unitBudget
  omega

private theorem bind_unitBudget (ctx : IndexedContext) (x : Var) (entry : Entry) (size : Nat)
    (fits : variableWidth x ≤ size) :
    (ctx.bindWithWork x entry).cost ≤ unitBudget size := by
  have work := bind_index_budget ctx x entry size fits
  unfold unitBudget
  omega

private theorem mark_unitBudget (ctx : IndexedContext) (x : Var) (moved : Bool) (entry : Entry)
    (size : Nat) (fits : variableWidth x ≤ size) :
    (ctx.markWithWork x moved entry).cost ≤ unitBudget size := by
  rw [markWithWork_cost, ← bindWithWork_cost ctx x (entry.read moved)]
  exact bind_unitBudget ctx x (entry.read moved) size fits


private def atomWorkWidth : Atom → Nat
  | .int _ value => intWidth value
  | .bool _ => 1
  | .copy x | .move x => variableWidth x

private theorem inferAtomType_budget (ctx : IndexedContext) (atom : Atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) :
    (inferAtomTypeWithWork ctx atom).2 ≤ unitBudget size + 1 := by
  cases atom with
  | int ty value =>
    change intWidth value ≤ size at fits
    change 4 * intWidth value + 4 ≤ _
    unfold unitBudget
    omega
  | bool => simp [inferAtomTypeWithWork, unitBudget]
  | copy x | move x =>
    exact Nat.succ_le_succ (lookup_unitBudget ctx x size fits)

private theorem useBinding_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (x : Var) (moved : Bool)
    (size : Nat) (keysFit : variableWidth x ≤ size) (declsFit : nameTotal decls ≤ size)
    (sized : ContextSized ctx size) :
    (useBindingWithWork decls ctx x moved).2 ≤ 3 * unitBudget size + 3 := by
  have lookup := lookup_unitBudget ctx x size keysFit
  simp only [useBindingWithWork, lookupWithWork_result]
  cases found : ctx.lookup x with
  | none => simp only; omega
  | some entry =>
    simp only
    have copy := isCopy_unitBudget decls entry.ty size declsFit (sized.values x entry found).1
    have mark := mark_unitBudget ctx x moved entry size keysFit
    split
    · split <;> simp only <;> omega
    · omega

private theorem useAtom_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (atom : Atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) (declsFit : nameTotal decls ≤ size) (sized : ContextSized ctx size) :
    (useAtomWithWork decls ctx atom).2 ≤ 3 * unitBudget size + 3 := by
  cases atom with
  | int | bool => simp [useAtomWithWork, unitBudget]
  | copy x | move x => exact useBinding_budget decls ctx x _ size fits declsFit sized

private theorem knownAtom_budget (ctx : IndexedContext) (atom : Atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) :
    (knownAtomWithWork ctx atom).2 ≤ unitBudget size + 1 := by
  cases atom with
  | int | bool | move => simp [knownAtomWithWork, unitBudget]
  | copy x => exact Nat.succ_le_succ (lookup_unitBudget ctx x size fits)

private theorem knownAtom_width (ctx : IndexedContext) (atom : Atom) (size : Nat)
    (fit : atomWorkWidth atom ≤ size) (large : 1 ≤ size) (sized : ContextSized ctx size) :
    knownWidth (knownAtomWithWork ctx atom).1 ≤ size := by
  rw [knownAtomWithWork_result]
  cases atom with
  | int => exact fit
  | bool | move => exact large
  | copy x =>
    simp only [knownAtom]
    cases found : ctx.lookup x with
    | none => exact large
    | some entry => exact (sized.values x entry found).2

private theorem atomBounds_budget (ctx : IndexedContext) (atom : Atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) :
    (atomBoundsWithWork ctx atom).2 ≤ unitBudget size + 1 := by
  cases atom with
  | int | bool | move => simp [atomBoundsWithWork, unitBudget]
  | copy x => exact Nat.succ_le_succ (lookup_unitBudget ctx x size fits)

private theorem min_inRange (ty : IntTy) : ty.inRange ty.min = true := by cases ty <;> decide
private theorem max_inRange (ty : IntTy) : ty.inRange ty.max = true := by cases ty <;> decide

private theorem atomBounds_width (ctx : IndexedContext) (atom : Atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) (large : 65 ≤ size) (sized : ContextSized ctx size)
    {ty : IntTy} {lo hi : Int}
    (bounds : (atomBoundsWithWork ctx atom).1 = some (ty, lo, hi)) :
    intWidth lo ≤ size ∧ intWidth hi ≤ size := by
  rw [atomBoundsWithWork_result] at bounds
  cases atom with
  | int ty value => cases bounds; exact ⟨fits, fits⟩
  | bool | move => cases bounds
  | copy x =>
    simp only [atomBounds] at bounds
    cases found : ctx.lookup x with
    | none => simp [found] at bounds
    | some entry =>
      have known := (sized.values x entry found).2
      simp only [found] at bounds
      split at bounds
      · rename_i t _ value _ knownEq
        cases bounds
        rw [knownEq] at known
        exact ⟨known, known⟩
      · rename_i t _ _ _ _
        cases bounds
        exact ⟨Nat.le_trans (intRangeWidth _ _ (min_inRange _)) large,
          Nat.le_trans (intRangeWidth _ _ (max_inRange _)) large⟩
      · contradiction


private theorem passWork_budget {ε α β : Type} (ran : Except ε α × Nat)
    (next : α → Except ε β × Nat) (headBudget tailBudget : Nat)
    (head : ran.2 ≤ headBudget)
    (tail : ∀ value, ran.1 = .ok value → (next value).2 ≤ tailBudget) :
    (passWork ran next).2 ≤ headBudget + tailBudget := by
  unfold passWork
  split
  · exact Nat.le_trans head (Nat.le_add_right _ _)
  · rename_i value success
    exact Nat.add_le_add head (tail value success)

private theorem readAtomsFrom_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (slot : Nat)
    (atoms : List Atom) (work size : Nat) (fits : ∀ atom ∈ atoms, atomWorkWidth atom ≤ size)
    (declsFit : nameTotal decls ≤ size) (sized : ContextSized ctx size) :
    (readAtomsFromWithWork decls ctx slot atoms work).2 ≤ work + atoms.length * (3 * unitBudget size + 4) := by
  induction atoms generalizing ctx slot work with
  | nil => simp [readAtomsFromWithWork]
  | cons atom rest ih =>
    have head := useAtom_budget decls ctx atom size (fits atom List.mem_cons_self) declsFit sized
    simp only [readAtomsFromWithWork, List.length_cons, Nat.add_mul, Nat.one_mul]
    split
    · simp only
      omega
    · rename_i next checked
      rw [useAtomWithWork_result] at checked
      have still := (useAtom_sized decls ctx next atom size sized checked).1
      have tail := ih next (slot + 1) (work + (useAtomWithWork decls ctx atom).2 + 1)
        (fun item included => fits item (List.mem_cons_of_mem _ included)) still
      exact Nat.le_trans tail (by omega)

private theorem scalarAtom_toCore_width (atom : Slice0.Atom) :
    atomWorkWidth atom.toCore = scalarAtomWidth atom := by
  cases atom <;> rfl

private theorem straightAtoms_fit (expr : StraightExpr) (size : Nat)
    (fits : straightExpressionSize expr ≤ size) :
    ∀ atom ∈ straightAtoms expr, atomWorkWidth atom ≤ size := by
  intro atom included
  cases expr with
  | scalar scalar =>
    cases scalar with
    | atom written =>
      simp [straightAtoms] at included
      subst atom
      rw [scalarAtom_toCore_width]
      change 1 + scalarAtomWidth written ≤ size at fits
      omega
    | add left right =>
      simp [straightAtoms] at included
      change 1 + scalarAtomWidth left + scalarAtomWidth right ≤ size at fits
      rcases included with rfl | rfl
      all_goals rw [scalarAtom_toCore_width]; omega
  | move x =>
    simp [straightAtoms] at included
    subst atom
    change 1 + variableWidth x ≤ size at fits
    change variableWidth x ≤ size
    omega
  | construct => simp [straightAtoms] at included

private theorem straightAtoms_count (expr : StraightExpr) : (straightAtoms expr).length ≤ 2 := by
  cases expr with
  | scalar written =>
    cases written with
    | atom => exact (show 1 ≤ 2 by decide)
    | add => exact (show 2 ≤ 2 by decide)
  | move => exact (show 1 ≤ 2 by decide)
  | construct => exact (show 0 ≤ 2 by decide)

private theorem readStraightAtoms_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (expr : StraightExpr)
    (size : Nat) (fits : straightExpressionSize expr ≤ size) (declsFit : nameTotal decls ≤ size)
    (sized : ContextSized ctx size) :
    (readAtomsWithWork decls ctx 0 (straightAtoms expr)).2 ≤ 6 * unitBudget size + 8 := by
  have work := readAtomsFrom_budget decls ctx 0 (straightAtoms expr) 0 size
    (straightAtoms_fit expr size fits) declsFit sized
  have count := Nat.mul_le_mul_right (3 * unitBudget size + 4) (straightAtoms_count expr)
  unfold readAtomsWithWork
  simp only [Nat.zero_add] at work
  exact Nat.le_trans work (Nat.le_trans count (by omega))


private theorem inferAddOperand_budget (ctx : IndexedContext) (atom : Atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) :
    (inferAddOperandWithWork ctx atom).2 ≤ unitBudget size + 2 := by
  exact Nat.succ_le_succ (inferAtomType_budget ctx atom size fits)

private theorem inferStraightExpr_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (expr : StraightExpr)
    (size : Nat) (fits : straightExpressionSize expr ≤ size) (declsFit : nameTotal decls ≤ size) :
    (inferStraightExprWithWork decls ctx expr).2 ≤ 2 * unitBudget size + 5 := by
  have atomFits := straightAtoms_fit expr size fits
  cases expr with
  | scalar written =>
    cases written with
    | atom atom =>
      have budget := inferAtomType_budget ctx atom.toCore size (atomFits _ List.mem_cons_self)
      change (inferAtomTypeWithWork ctx atom.toCore).2 ≤ _
      omega
    | add left right =>
      have first := inferAddOperand_budget ctx left.toCore size (atomFits _ List.mem_cons_self)
      have second := inferAddOperand_budget ctx right.toCore size
        (atomFits _ (List.mem_cons_of_mem _ List.mem_cons_self))
      simp only [inferStraightExprWithWork, inferStraightAddWithWork]
      apply Nat.le_trans (m := (unitBudget size + 2) + (unitBudget size + 3))
      · apply passWork_budget
        · exact first
        · intro value _
          apply passWork_budget (headBudget := unitBudget size + 2) (tailBudget := 1)
          · exact second
          · intro rightValue _
            split <;> exact Nat.le_refl 1
      · omega
  | move x =>
    have budget := inferAtomType_budget ctx (.move x) size (atomFits _ List.mem_cons_self)
    change (inferAtomTypeWithWork ctx (.move x)).2 ≤ _
    omega
  | construct name =>
    change 1 + name.text.utf8ByteSize ≤ size at fits
    have budget := findDecl_unitBudget decls name size declsFit (by omega)
    change (findDeclWithWork name decls).2 + 2 ≤ _
    omega

private theorem inferStraightAtom_typeWidth (ctx : IndexedContext) (atom : Atom) (size : Nat)
    (base : 1 ≤ size) (sized : ContextSized ctx size) {actual : Ty}
    (ran : (inferStraightAtomWithWork ctx atom).1 = .ok actual) :
    typeWidth actual ≤ size := by
  simp only [inferStraightAtomWithWork, passFault, inferAtomTypeWithWork_result] at ran
  cases atom with
  | int ty value =>
    simp only [inferAtomType] at ran
    split at ran <;> simp [Except.mapError] at ran
    subst actual
    exact base
  | bool value =>
    cases ran
    exact base
  | copy x | move x =>
    simp only [inferAtomType] at ran
    cases found : ctx.lookup x with
    | none => simp [found, Except.mapError] at ran
    | some entry =>
      simp [found, Except.mapError] at ran
      subst actual
      exact (sized.values x entry found).1

private theorem inferStraightExpr_typeWidth (decls : StraightDeclIndex) (ctx : IndexedContext) (expr : StraightExpr)
    (size : Nat) (base : 1 ≤ size) (fits : straightExpressionSize expr ≤ size)
    (sized : ContextSized ctx size) {actual : Ty}
    (ran : (inferStraightExprWithWork decls ctx expr).1 = .ok actual) :
    typeWidth actual ≤ size := by
  cases expr with
  | scalar written =>
    cases written with
    | atom atom => exact inferStraightAtom_typeWidth ctx atom.toCore size base sized ran
    | add left right =>
      simp only [inferStraightExprWithWork, inferStraightAddWithWork, passWork_result,
        passFault, inferAddOperandWithWork_result] at ran
      cases l : inferAddOperand ctx left.toCore with
      | error => simp [l, Except.mapError, Except.bind] at ran
      | ok leftTy =>
        cases r : inferAddOperand ctx right.toCore with
        | error => simp [l, r, Except.mapError, Except.bind] at ran
        | ok rightTy =>
          simp only [l, r, Except.mapError, Except.bind] at ran
          split at ran <;> try contradiction
          cases ran
          exact base
  | move x => exact inferStraightAtom_typeWidth ctx (.move x) size base sized ran
  | construct name =>
    simp only [inferStraightExprWithWork, inferConstructWithWork, findDeclWithWork_result] at ran
    split at ran
    · contradiction
    · split at ran <;> try contradiction
      cases ran
      change 1 + name.text.utf8ByteSize ≤ size at fits
      change name.text.utf8ByteSize + 1 ≤ size
      omega

private theorem tyComparison_budget (left right : Ty) (size : Nat)
    (leftFit : typeWidth left ≤ size) (rightFit : typeWidth right ≤ size) :
    tyComparisonWork left right ≤ unitBudget size := by
  cases left <;> cases right <;>
    simp [tyComparisonWork, nominalComparisonWork, typeWidth, unitBudget] at *
  omega

private theorem requireStraightType_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (expected : Ty)
    (expr : StraightExpr) (size : Nat) (base : 1 ≤ size)
    (fits : straightExpressionSize expr ≤ size) (expectedFit : typeWidth expected ≤ size)
    (declsFit : nameTotal decls ≤ size) (sized : ContextSized ctx size) :
    (requireStraightTypeWithWork decls ctx expected expr).2 ≤ 3 * unitBudget size + 5 := by
  unfold requireStraightTypeWithWork
  have head := inferStraightExpr_budget decls ctx expr size fits declsFit
  apply Nat.le_trans (m := (2 * unitBudget size + 5) + unitBudget size)
  · apply passWork_budget
    · exact head
    · intro actual ran
      exact tyComparison_budget actual expected size
        (inferStraightExpr_typeWidth decls ctx expr size base fits sized ran) expectedFit
  · omega


private theorem permitsAddition_budget (ctx : IndexedContext) (left right : Atom) (size : Nat)
    (leftFit : atomWorkWidth left ≤ size) (rightFit : atomWorkWidth right ≤ size)
    (large : 65 ≤ size) (sized : ContextSized ctx size) :
    (permitsAdditionWithWork ctx left right).2 ≤ 3 * unitBudget size := by
  have leftCost := atomBounds_budget ctx left size leftFit
  have rightCost := atomBounds_budget ctx right size rightFit
  simp only [permitsAdditionWithWork]
  split
  · rename_i ty a b other c d leftEq rightEq
    have leftWidth := atomBounds_width ctx left size leftFit large sized leftEq
    have rightWidth := atomBounds_width ctx right size rightFit large sized rightEq
    rcases leftWidth with ⟨aWidth, bWidth⟩
    rcases rightWidth with ⟨cWidth, dWidth⟩
    unfold intWidth at aWidth bWidth cWidth dWidth
    simp only
    unfold unitBudget at *
    omega
  · simp only
    unfold unitBudget at *
    omega

private theorem knownAdd_budget (ctx : IndexedContext) (left right : Atom) (size : Nat)
    (leftFit : atomWorkWidth left ≤ size) (rightFit : atomWorkWidth right ≤ size)
    (large : 1 ≤ size) (sized : ContextSized ctx size) :
    (knownAddWithWork ctx left right).2 ≤ 3 * unitBudget size := by
  have leftCost := knownAtom_budget ctx left size leftFit
  have rightCost := knownAtom_budget ctx right size rightFit
  have leftWidth := knownAtom_width ctx left size leftFit large sized
  have rightWidth := knownAtom_width ctx right size rightFit large sized
  simp only [knownAddWithWork]
  split
  · rename_i ty a other b leftEq rightEq
    simp only [leftEq, knownWidth, intWidth] at leftWidth
    simp only [rightEq, knownWidth, intWidth] at rightWidth
    simp only
    unfold unitBudget at *
    omega
  · simp only
    unfold unitBudget at *
    omega

private theorem permitsStraight_budget (policy : ArithmeticPolicy) (ctx : IndexedContext)
    (expr : StraightExpr) (size : Nat) (fits : straightExpressionSize expr ≤ size)
    (large : 65 ≤ size) (sized : ContextSized ctx size) :
    (permitsStraightWithWork policy ctx expr).2 ≤ 3 * unitBudget size := by
  have atomFits := straightAtoms_fit expr size fits
  cases expr with
  | move | construct => simp [permitsStraightWithWork, unitBudget] <;> omega
  | scalar scalar =>
    cases scalar with
    | atom => simp [permitsStraightWithWork, unitBudget] <;> omega
    | add left right =>
      cases policy with
      | runtime => simp [permitsStraightWithWork, unitBudget] <;> omega
      | static =>
        exact permitsAddition_budget ctx left.toCore right.toCore size
          (atomFits _ List.mem_cons_self) (atomFits _ (List.mem_cons_of_mem _ List.mem_cons_self))
          large sized

private theorem knownStraight_budget (ctx : IndexedContext) (expr : StraightExpr)
    (size : Nat) (fits : straightExpressionSize expr ≤ size)
    (base : 1 ≤ size) (sized : ContextSized ctx size) :
    (knownStraightExprWithWork ctx expr).2 ≤ 3 * unitBudget size := by
  have atomFits := straightAtoms_fit expr size fits
  cases expr with
  | move | construct => simp [knownStraightExprWithWork, unitBudget] <;> omega
  | scalar scalar =>
    cases scalar with
    | atom atom =>
      have work := knownAtom_budget ctx atom.toCore size (atomFits _ List.mem_cons_self)
      change (knownAtomWithWork ctx atom.toCore).2 ≤ _
      unfold unitBudget at *
      omega
    | add left right =>
      exact knownAdd_budget ctx left.toCore right.toCore size
        (atomFits _ List.mem_cons_self) (atomFits _ (List.mem_cons_of_mem _ List.mem_cons_self))
        base sized

private theorem knownStraightFields_budget (ctx : IndexedContext) (expr : StraightExpr)
    (size : Nat) (fits : straightExpressionSize expr ≤ size) :
    (knownStraightFieldsWithWork ctx expr).2 ≤ unitBudget size + 1 := by
  have atomFits := straightAtoms_fit expr size fits
  cases expr with
  | scalar scalar =>
    cases scalar with
    | add => simp [knownStraightFieldsWithWork, unitBudget]
    | atom atom =>
      cases atom with
      | lit => simp [knownStraightFieldsWithWork, unitBudget]
      | var x => exact Nat.succ_le_succ (lookup_unitBudget ctx x size (atomFits _ List.mem_cons_self))
  | move x => exact Nat.succ_le_succ (lookup_unitBudget ctx x size (atomFits _ List.mem_cons_self))
  | construct => simp [knownStraightFieldsWithWork, unitBudget]

private theorem checkStraightExpr_budget (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) (size : Nat)
    (fits : straightExpressionSize expr ≤ size) (tyFit : typeWidth ty ≤ size)
    (declsFit : nameTotal decls ≤ size) (large : 65 ≤ size) (sized : ContextSized ctx size) :
    (checkStraightExprWithWork policy decls ctx ty expr).2 ≤ 12 * unitBudget size + 13 := by
  unfold checkStraightExprWithWork
  apply Nat.le_trans (m := (3 * unitBudget size + 5) +
    ((6 * unitBudget size + 8) + 3 * unitBudget size))
  · apply passWork_budget
    · exact requireStraightType_budget decls ctx ty expr size (by omega) fits tyFit declsFit sized
    · intro _ _
      apply passWork_budget (headBudget := 6 * unitBudget size + 8) (tailBudget := 3 * unitBudget size)
      · exact readStraightAtoms_budget decls ctx expr size fits declsFit sized
      · intro _ _
        have budget := permitsStraight_budget policy ctx expr size fits large sized
        exact budget
  · omega


open StageInterface (StraightBinding StraightType)

private theorem straightType_width (ty : StraightType) : typeWidth ty.toCore ≤ ty.workSize := by
  cases ty with
  | u8 => exact Nat.le_refl 1
  | nominal name =>
    change name.text.utf8ByteSize + 1 ≤ 1 + name.text.utf8ByteSize
    omega

private theorem checkNamedBinding_budget (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (x : Var) (ty : Ty) (expr : StraightExpr) (size : Nat)
    (keyFit : variableWidth x ≤ size) (tyFit : typeWidth ty ≤ size)
    (exprFit : straightExpressionSize expr ≤ size) (declsFit : nameTotal decls ≤ size)
    (large : 65 ≤ size) (sized : ContextSized ctx size) :
    (checkNamedBindingWithWork policy decls ctx x ty expr).2 ≤ 18 * unitBudget size + 16 := by
  have lookup := lookup_unitBudget ctx x size keyFit
  have check := checkStraightExpr_budget policy decls ctx ty expr size exprFit tyFit declsFit large sized
  have known := knownStraight_budget ctx expr size exprFit (by omega) sized
  have fields := knownStraightFields_budget ctx expr size exprFit
  simp only [checkNamedBindingWithWork]
  split
  · simp only
    omega
  · apply Nat.le_trans (m := (13 * unitBudget size + 14) + (5 * unitBudget size + 2))
    · apply passWork_budget
      · simp only
        omega
      · intro next _
        have bind := bind_unitBudget next x
          { ty := ty, live := true, used := false, known := (knownStraightExprWithWork ctx expr).1,
            kfields := (knownStraightFieldsWithWork ctx expr).1 } size keyFit
        simp only
        omega
    · omega

private theorem checkWildBinding_budget (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) (size : Nat)
    (tyFit : typeWidth ty ≤ size) (exprFit : straightExpressionSize expr ≤ size)
    (declsFit : nameTotal decls ≤ size) (large : 65 ≤ size) (sized : ContextSized ctx size) :
    (checkWildBindingWithWork policy decls ctx ty expr).2 ≤ 18 * unitBudget size + 16 := by
  have check := checkStraightExpr_budget policy decls ctx ty expr size exprFit tyFit declsFit large sized
  have copy := isCopy_unitBudget decls ty size declsFit tyFit
  unfold checkWildBindingWithWork
  apply Nat.le_trans (m := (12 * unitBudget size + 13) + (unitBudget size + 2))
  · apply passWork_budget
    · exact check
    · intro next _
      simp only
      omega
  · omega

private theorem checkDestructure_budget (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (name : Name) (expr : StraightExpr) (size : Nat)
    (nameFit : name.text.utf8ByteSize + 1 ≤ size) (exprFit : straightExpressionSize expr ≤ size)
    (declsFit : nameTotal decls ≤ size) (large : 65 ≤ size) (sized : ContextSized ctx size) :
    (checkDestructureWithWork policy decls ctx name expr).2 ≤ 18 * unitBudget size + 16 := by
  have check := checkStraightExpr_budget policy decls ctx (.struct name) expr size exprFit nameFit declsFit large sized
  have lookup := findDecl_unitBudget decls name size declsFit nameFit
  unfold checkDestructureWithWork
  apply Nat.le_trans (m := (12 * unitBudget size + 13) + (unitBudget size + 2))
  · apply passWork_budget
    · exact check
    · intro next _
      simp only
      omega
  · omega

private theorem checkStraightBinding_budget (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (binding : StraightBinding) (size : Nat)
    (fits : straightBindingSize binding ≤ size) (declsFit : nameTotal decls ≤ size)
    (large : 65 ≤ size) (sized : ContextSized ctx size) :
    (checkStraightBindingWithWork policy decls ctx binding).2 ≤ 18 * unitBudget size + 16 := by
  cases binding with
  | slice0 statement =>
    change 1 + variableWidth statement.x + scalarExpressionSize statement.e ≤ size at fits
    exact checkNamedBinding_budget policy decls ctx statement.x (.scalar (.int .u8)) (.scalar statement.e) size
      (by omega) (show 1 ≤ size by omega) (show scalarExpressionSize statement.e ≤ size by omega) declsFit large sized
  | bind binder ty expr =>
    have width := straightType_width ty
    change 1 + binder.workSize + ty.workSize + straightExpressionSize expr ≤ size at fits
    cases binder with
    | name x =>
      change 1 + variableWidth x + ty.workSize + straightExpressionSize expr ≤ size at fits
      exact checkNamedBinding_budget policy decls ctx x ty.toCore expr size
        (by omega) (by omega) (by omega) declsFit large sized
    | wild =>
      exact checkWildBinding_budget policy decls ctx ty.toCore expr size
        (by omega) (by omega) declsFit large sized
  | destructure name expr =>
    change 1 + name.text.utf8ByteSize + straightExpressionSize expr ≤ size at fits
    exact checkDestructure_budget policy decls ctx name expr size
      (by omega) (by omega) declsFit large sized

private theorem checkNamedBinding_sized (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (x : Var) (ty : Ty) (expr : StraightExpr) (size : Nat)
    (keyFit : variableWidth x ≤ size) (tyFit : typeWidth ty ≤ size)
    (exprFit : straightExpressionSize expr ≤ size) (large : 65 ≤ size)
    (sized : ContextSized ctx size) (room : ctx.order.length < size)
    (ran : (checkNamedBindingWithWork policy decls ctx x ty expr).1 = .ok next) :
    ContextSized next size ∧ next.order.length ≤ ctx.order.length + 1 := by
  simp only [checkNamedBindingWithWork, bindWithWork_result] at ran
  split at ran
  · contradiction
  · simp only [passWork_result] at ran
    cases checked : (checkStraightExprWithWork policy decls ctx ty expr).1 with
    | error => simp [checked, Except.bind] at ran
    | ok intermediate =>
      simp only [checked, Except.bind, Except.ok.injEq] at ran
      subst next
      have ⟨still, order⟩ := checkStraightExpr_sized policy decls ctx intermediate ty expr size sized checked
      refine ⟨still.bind (by rwa [order]) keyFit ⟨tyFit, knownStraight_width ctx size sized large expr exprFit⟩, ?_⟩
      rw [bind_order, List.length_cons, order]
      exact Nat.le_refl _

private theorem checkWildBinding_sized (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (ty : Ty) (expr : StraightExpr) (size : Nat)
    (sized : ContextSized ctx size)
    (ran : (checkWildBindingWithWork policy decls ctx ty expr).1 = .ok next) :
    ContextSized next size ∧ next.order.length ≤ ctx.order.length + 1 := by
  simp only [checkWildBindingWithWork, passWork_result] at ran
  cases checked : (checkStraightExprWithWork policy decls ctx ty expr).1 with
  | error => simp [checked, Except.bind] at ran
  | ok intermediate =>
    simp only [checked, Except.bind] at ran
    split at ran <;> try contradiction
    cases ran
    obtain ⟨still, order⟩ := checkStraightExpr_sized policy decls ctx next ty expr size sized checked
    rw [order]
    exact ⟨still, Nat.le_succ _⟩

private theorem checkDestructure_sized (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (name : Name) (expr : StraightExpr) (size : Nat)
    (sized : ContextSized ctx size)
    (ran : (checkDestructureWithWork policy decls ctx name expr).1 = .ok next) :
    ContextSized next size ∧ next.order.length ≤ ctx.order.length + 1 := by
  simp only [checkDestructureWithWork, passWork_result] at ran
  cases checked : (checkStraightExprWithWork policy decls ctx (.struct name) expr).1 with
  | error => simp [checked, Except.bind] at ran
  | ok intermediate =>
    simp only [checked, Except.bind] at ran
    split at ran
    · contradiction
    · split at ran <;> try contradiction
      cases ran
      obtain ⟨still, order⟩ := checkStraightExpr_sized policy decls ctx next (.struct name) expr size sized checked
      rw [order]
      exact ⟨still, Nat.le_succ _⟩

private theorem checkStraightBinding_sized (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (binding : StraightBinding) (size : Nat)
    (fits : straightBindingSize binding ≤ size) (large : 65 ≤ size)
    (sized : ContextSized ctx size) (room : ctx.order.length < size)
    (ran : (checkStraightBindingWithWork policy decls ctx binding).1 = .ok next) :
    ContextSized next size ∧ next.order.length ≤ ctx.order.length + 1 := by
  cases binding with
  | slice0 statement =>
    change 1 + variableWidth statement.x + scalarExpressionSize statement.e ≤ size at fits
    exact checkNamedBinding_sized policy decls ctx next statement.x (.scalar (.int .u8))
      (.scalar statement.e) size (by omega) (show 1 ≤ size by omega)
      (show scalarExpressionSize statement.e ≤ size by omega) large sized room ran
  | bind binder ty expr =>
    have width := straightType_width ty
    change 1 + binder.workSize + ty.workSize + straightExpressionSize expr ≤ size at fits
    cases binder with
    | name x =>
      change 1 + variableWidth x + ty.workSize + straightExpressionSize expr ≤ size at fits
      exact checkNamedBinding_sized policy decls ctx next x ty.toCore expr size
        (by omega) (by omega) (by omega) large sized room ran
    | wild => exact checkWildBinding_sized policy decls ctx next ty.toCore expr size sized ran
  | destructure name expr => exact checkDestructure_sized policy decls ctx next name expr size sized ran


open StageInterface (StraightEnd)

private theorem snapshot_fieldsFit (ctx : IndexedContext) (size : Nat)
    (sized : ContextSized ctx size) :
    ∀ row ∈ ctx.snapshot, typeWidth row.2.ty ≤ size := by
  intro row included
  rw [snapshot_eq, List.mem_filterMap] at included
  obtain ⟨key, _, emitted⟩ := included
  cases found : ctx.lookup key with
  | none => simp [found] at emitted
  | some entry =>
    simp [found] at emitted
    subst row
    exact (sized.values key entry found).1

private theorem finishRows_budget (decls : StraightDeclIndex) (atReturn : Bool) (ctx : Ctx) (work size : Nat)
    (declsFit : nameTotal decls ≤ size) (fieldsFit : ∀ row ∈ ctx, typeWidth row.2.ty ≤ size) :
    (finishRowsWithWork decls atReturn ctx work).2 ≤ work + ctx.length * (unitBudget size + 2) := by
  induction ctx generalizing work with
  | nil => simp [finishRowsWithWork]
  | cons row rest ih =>
    obtain ⟨x, entry⟩ := row
    have copy := isCopy_unitBudget decls entry.ty size declsFit (fieldsFit _ List.mem_cons_self)
    have restFits : ∀ item ∈ rest, typeWidth item.2.ty ≤ size :=
      fun item included => fieldsFit item (List.mem_cons_of_mem _ included)
    cases atReturn with
    | false =>
      by_cases used : entry.used = true
      · have tail := ih (work + 1) restFits
        simp only [finishRowsWithWork, Bool.false_eq_true, ↓reduceIte, Bool.false_and,
          Nat.add_zero, used, List.length_cons, Nat.add_mul, Nat.one_mul]
        exact Nat.le_trans tail (by omega)
      · simp [finishRowsWithWork, used, Nat.add_mul]
        omega
    | true =>
      by_cases live : (!((entry.ty.isCopyWithWork decls).1) && entry.live) = true
      · simp only [finishRowsWithWork, ↓reduceIte, Bool.true_and, live, List.length_cons,
          Nat.add_mul, Nat.one_mul]
        omega
      · by_cases used : entry.used = true
        · have tail := ih (work + (entry.ty.isCopyWithWork decls).2 + 1) restFits
          simp only [finishRowsWithWork, ↓reduceIte, Bool.true_and, live, used, List.length_cons,
            Nat.add_mul, Nat.one_mul]
          exact Nat.le_trans tail (by omega)
        · simp [finishRowsWithWork, live, used, Nat.add_mul]
          omega

private theorem finishIndexed_budget (decls : StraightDeclIndex) (atReturn : Bool) (ctx : IndexedContext)
    (size : Nat) (declsFit : nameTotal decls ≤ size) (sized : ContextSized ctx size) :
    (finishIndexedWithWork decls atReturn ctx).2 ≤ 2 * size * (unitBudget size + 2) := by
  have fieldsFit := snapshot_fieldsFit ctx size sized
  have snapshot := snapshot_sized_budget ctx size sized
  have count : ctx.snapshot.length ≤ ctx.order.length := by
    rw [snapshot_eq]
    apply List.length_filterMap_le
  have finish := finishRows_budget decls atReturn ctx.snapshot ctx.snapshotWithWork.cost size declsFit fieldsFit
  have slots := Nat.mul_le_mul_right (unitBudget size + 2) (Nat.le_trans count sized.count)
  have rowCap := Nat.mul_le_mul_right (unitBudget size + 2) sized.count
  change (finishRowsWithWork decls atReturn ctx.snapshot ctx.snapshotWithWork.cost).2 ≤ _
  rw [show 2 * size = size + size by omega, Nat.add_mul]
  omega

private def terminalBudget (size : Nat) : Nat :=
  2 * size * (unitBudget size + 2) + 6 * unitBudget size + 8

private theorem checkStraightEnd_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (ending : StraightEnd)
    (size : Nat) (declsFit : nameTotal decls ≤ size) (sized : ContextSized ctx size)
    (large : 65 ≤ size) (fits : straightEndSize ending ≤ size) :
    (checkStraightEndWithWork decls ctx ending).2 ≤ terminalBudget size := by
  cases ending with
  | abort =>
    have bound := finishIndexed_budget decls false ctx size declsFit sized
    change (finishIndexedWithWork decls false ctx).2 ≤ _
    unfold terminalBudget
    omega
  | ret atom span =>
    change 1 + scalarAtomWidth atom ≤ size at fits
    have atomFit : atomWorkWidth atom.toCore ≤ size := by rw [scalarAtom_toCore_width]; omega
    have exprFit : straightExpressionSize (.scalar (.atom atom)) ≤ size := fits
    have typed := requireStraightType_budget decls ctx (.scalar (.int .u8)) (.scalar (.atom atom))
      size (by omega) exprFit (by exact Nat.le_trans (by decide : 1 ≤ 65) large) declsFit sized
    have used := useAtom_budget decls ctx atom.toCore size atomFit declsFit sized
    simp only [checkStraightEndWithWork, terminalBudget]
    apply Nat.le_trans (m := (3 * unitBudget size + 5) +
      ((3 * unitBudget size + 3) + 2 * size * (unitBudget size + 2)))
    · apply passWork_budget
      · exact typed
      · intro _ _
        apply passWork_budget (headBudget := 3 * unitBudget size + 3)
          (tailBudget := 2 * size * (unitBudget size + 2))
        · exact used
        · intro next ran
          simp only [passFault, useAtomWithWork_result] at ran
          have successful : useAtom decls ctx atom.toCore = .ok next := by
            cases actual : useAtom decls ctx atom.toCore <;> simp [actual, Except.mapError] at ran ⊢
            exact ran
          have still := (useAtom_sized decls ctx next atom.toCore size sized successful).1
          exact finishIndexed_budget decls true next size declsFit still
    · omega


private def statementBudget (size : Nat) : Nat := 18 * unitBudget size + 17

private theorem emitPending_cost {β : Type} (emit : PendingDischarge → WorkM β)
    (free : ∀ row, (emit row).cost = 0)
    (pending : List PendingDischarge) (emitted : WorkM (List β)) :
    (emitPendingWithWork emit pending emitted).cost = emitted.cost + pending.length := by
  induction pending generalizing emitted with
  | nil => rfl
  | cons item rest ih =>
    simp only [emitPendingWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, ih, List.length_cons, free, Nat.add_zero]
    omega

private theorem checkStraightRows_budget {β : Type} (emit : PendingDischarge → WorkM β)
    (free : ∀ row, (emit row).cost = 0) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α)
    (ctx : IndexedContext) (position : Nat) (pending : List PendingDischarge) (work : WorkM Unit) (size : Nat)
    (large : 65 ≤ size) (declsFit : nameTotal decls ≤ size)
    (endingFit : straightEndSize ending ≤ size)
    (fits : ∀ item ∈ rows, straightBindingSize (bindingOf item) ≤ size)
    (sized : ContextSized ctx size) (capacity : ctx.order.length + rows.length ≤ size) :
    (checkStraightRowsWithWork emit policy decls ending bindingOf rows ctx position pending work).cost ≤
      work.cost + rows.length * (statementBudget size + 1) +
        pending.length + terminalBudget size + 1 := by
  induction rows generalizing ctx position pending work with
  | nil =>
    have budget := checkStraightEnd_budget decls ctx ending size declsFit sized large endingFit
    simp only [checkStraightRowsWithWork, WorkM.bind, WorkM.charge, WorkM.account, Pure.pure, WorkM.pure, Nat.add_zero, List.length_nil, Nat.zero_mul]
    split
    · simp only
      omega
    · simp only
      rw [emitPending_cost emit free]
      change work.cost + (checkStraightEndWithWork decls ctx ending).2 + 1 + pending.length ≤ _
      omega
  | cons row rest ih =>
    have rowFit := fits row List.mem_cons_self
    have restFits : ∀ item ∈ rest, straightBindingSize (bindingOf item) ≤ size :=
      fun item included => fits item (List.mem_cons_of_mem _ included)
    have budget := checkStraightBinding_budget policy decls ctx (bindingOf row) size
      rowFit declsFit large sized
    simp only [checkStraightRowsWithWork, WorkM.bind, WorkM.charge, WorkM.account, Pure.pure, WorkM.pure, Nat.add_zero, List.length_cons, Nat.add_mul, Nat.one_mul]
    split
    · simp only
      unfold statementBudget
      omega
    · rename_i next checked
      have room : ctx.order.length < size := by
        simp only [List.length_cons] at capacity
        omega
      have ⟨still, nextCount⟩ := checkStraightBinding_sized policy decls ctx next (bindingOf row)
        size rowFit large sized room checked
      have nextCapacity : next.order.length + rest.length ≤ size := by
        simp only [List.length_cons] at capacity
        omega
      cases seen : pendingDischarge ctx position policy (bindingOf row).toCore with
      | none =>
        simp only
        exact Nat.le_trans (ih next (position + 1) pending _ restFits still nextCapacity)
          (by dsimp only [WorkM.charge]; unfold statementBudget; omega)
      | some item =>
        simp only
        have tail := ih next (position + 1) (item :: pending)
          (WorkM.charge (work.cost + (checkStraightBindingWithWork policy decls ctx (bindingOf row)).2 + 1))
          restFits still nextCapacity
        simp only [List.length_cons, WorkM.charge] at tail
        exact Nat.le_trans tail (by unfold statementBudget; omega)

theorem checkStraightBodyWithWork_budget {β : Type} (emit : PendingDischarge → WorkM β)
    (free : ∀ row, (emit row).cost = 0) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α) (size : Nat)
    (large : 65 ≤ size) (declsFit : nameTotal decls ≤ size) (endingFit : straightEndSize ending ≤ size)
    (fits : ∀ item ∈ rows, straightBindingSize (bindingOf item) ≤ size) (count : rows.length ≤ size) :
    (checkStraightBodyWithWork emit policy decls ending bindingOf rows).cost ≤
      size * (statementBudget size + 1) + terminalBudget size + 1 := by
  have body := checkStraightRows_budget emit free policy decls ending bindingOf rows .empty 0 [] (pure ()) size
    large declsFit endingFit fits (.empty size) (by simpa [empty] using count)
  simp only [List.length_nil, Nat.add_zero, Nat.zero_add, Pure.pure, WorkM.pure] at body
  have scaled := Nat.mul_le_mul_right (statementBudget size + 1) count
  exact Nat.le_trans body (by omega)

end ConcreteSpec.IndexedContext

namespace ConcreteSpec.StageInterface
open IndexedContext

private def declarationInputSize (row : Name × Surface0.Span) : Nat :=
  1 + row.1.text.utf8ByteSize

private def locatedBindingSize (row : LocatedStraightBinding) : Nat :=
  straightBindingSize row.statement

/-- The widths of identifiers and integer payloads, with one unit for each
binding and declaration. The fixed allowance includes the largest scalar type. -/
def AdmissionView.workSize (view : AdmissionView) : Nat :=
  65 + (view.located.declarations.map declarationInputSize).sum +
    (view.located.bindings.map locatedBindingSize).sum + straightEndSize view.located.ending

private theorem destinationWidth_le_bindingSize (binding : StraightBinding) :
    binding.destinationWidth ≤ straightBindingSize binding := by
  have width (x : Var) : x.id.log2 + 1 ≤ variableWidth x := by
    have pow : 2 ^ x.id.log2 ≤ x.id + 1 := by
      by_cases zero : x.id = 0
      · simp [zero]
      · exact Nat.le_trans (Nat.log2_self_le zero) (Nat.le_succ _)
    have log := (Nat.le_log2 (n := x.id + 1) (by omega)).mpr pow
    exact Nat.succ_le_succ log
  cases binding with
  | slice0 statement =>
    simpa only [StraightBinding.destinationWidth, StraightBinding.destination, Option.map_some,
      Option.getD_some, straightBindingSize] using Nat.le_trans (width statement.x)
        (show variableWidth statement.x ≤ 1 + variableWidth statement.x +
          scalarExpressionSize statement.e by omega)
  | bind binder ty expr =>
    cases binder with
    | wild => simp [StraightBinding.destinationWidth, StraightBinding.destination]
    | name x =>
      simp only [StraightBinding.destinationWidth, StraightBinding.destination, Option.map_some,
        Option.getD_some, straightBindingSize, Binder.workSize]
      have bound := width x
      omega
  | destructure => simp [StraightBinding.destinationWidth, StraightBinding.destination]

theorem AdmissionView.destinationWidths_le_workSize (view : AdmissionView) :
    view.located.destinationWidths ≤ view.workSize := by
  have budget (rows : List LocatedStraightBinding) :
      (rows.map (·.statement.destinationWidth)).sum ≤ (rows.map locatedBindingSize).sum := by
    induction rows with
    | nil => exact Nat.le_refl 0
    | cons row rest ih =>
      have width : row.statement.destinationWidth ≤ locatedBindingSize row :=
        destinationWidth_le_bindingSize row.statement
      simp only [List.map_cons, List.sum_cons]
      omega
  have rows := budget view.located.bindings
  unfold StraightProgram.destinationWidths workSize
  omega

private theorem rowCost_le_total {α : Type} (rows : List α) (cost : α → Nat)
    (row : α) (included : row ∈ rows) :
    cost row ≤ (rows.map cost).sum := by
  induction rows with
  | nil => contradiction
  | cons first rest ih =>
    simp only [List.mem_cons] at included
    simp only [List.map_cons, List.sum_cons]
    rcases included with rfl | later
    · omega
    · have tail := ih later
      omega

private theorem length_le_total {α : Type} (rows : List α) (cost : α → Nat)
    (positive : ∀ row ∈ rows, 1 ≤ cost row) :
    rows.length ≤ (rows.map cost).sum := by
  induction rows with
  | nil => exact Nat.le_refl 0
  | cons row rest ih =>
    have first := positive row List.mem_cons_self
    have tail := ih (fun item included => positive item (List.mem_cons_of_mem _ included))
    simp only [List.length_cons, List.map_cons, List.sum_cons]
    omega

private theorem straightBindingSize_positive (row : StraightBinding) : 1 ≤ straightBindingSize row := by
  cases row <;> simp only [straightBindingSize] <;> omega

private theorem convertedDecls_nameTotal (rows : List (Name × Surface0.Span)) :
    nameTotal (convertDeclarations rows).result = (rows.map declarationInputSize).sum := by
  simp only [convertDeclarations_result, nameTotal,
    List.map_map]
  rfl

private theorem convertDecls_checkWork (rows : List (Name × Surface0.Span)) :
    (checkedDeclIndex (convertDeclarations rows).result).2 ≤
      50 * (rows.map declarationInputSize).sum := by
  have checked := checkDecls_work_le (convertDeclarations rows).result
  simp only [convertDeclarations_result, List.map_map,
    Function.comp_def, List.map_nil, List.sum_nil, Nat.add_zero] at checked
  simp only [convertDeclarations_result]
  change (checkDeclsWithWork _).2 ≤ _
  apply Nat.le_trans checked
  clear checked
  induction rows with
  | nil => exact Nat.le_refl 0
  | cons row rest ih =>
    simp only [List.map_cons, List.sum_cons, Nat.mul_add]
    have head : NameTrie.declarationBudget row.1 + 1 ≤ 50 * declarationInputSize row := by
      unfold NameTrie.declarationBudget declarationInputSize
      omega
    omega

/-- A single formula reserves declaration indexing, each statement and
terminator, and the ordered discharge rows issued on success. -/
def admissionWorkBudget (size : Nat) : Nat :=
  size * (statementBudget size + 1) + terminalBudget size + 63 * size + 2

theorem AdmissionView.checkPositionsWithWork_bound (view : AdmissionView) (policy : ArithmeticPolicy) :
    (view.checkPositionsWithWork policy).cost ≤ admissionWorkBudget view.workSize := by
  let p := view.located
  let size := view.workSize
  have sizeEq : size = 65 + (p.declarations.map declarationInputSize).sum +
      (p.bindings.map locatedBindingSize).sum + straightEndSize p.ending := rfl
  have count : p.bindings.length ≤ size := by
    have tally := length_le_total p.bindings locatedBindingSize
      (fun row _ => straightBindingSize_positive row.statement)
    omega
  have declCount : p.declarations.length ≤ size := by
    have tally := length_le_total p.declarations declarationInputSize
      (fun row _ => by unfold declarationInputSize; omega)
    omega
  have declSize : nameTotal (convertDeclarations p.declarations).result ≤ size := by
    rw [convertedDecls_nameTotal]
    omega
  have fit : ∀ row ∈ p.bindings, straightBindingSize row.statement ≤ size := by
    intro row included
    have tally := rowCost_le_total p.bindings locatedBindingSize row included
    change locatedBindingSize row ≤ size
    omega
  have metered := convertDecls_checkWork p.declarations
  have location := view.locatedWithWork_work_le
  change view.locatedWithWork.cost ≤ 5 * p.bindings.length at location
  change _ ≤ admissionWorkBudget size
  simp only [checkPositionsWithWork, checkViewWork, WorkM.bind, locatedWithWork_result]
  change view.locatedWithWork.cost + (checkLocatedWork projectPosition p policy).cost ≤ _
  unfold checkLocatedWork admissionWorkBudget
  simp only [WorkM.attach, WorkM.bind, WorkM.charge, convertDeclarations_cost]
  split
  · simp only [Pure.pure, WorkM.pure]
    omega
  · rename_i table checked
    let index : StraightDeclIndex := ⟨(convertDeclarations p.declarations).result, table,
      checkedDeclIndex_represents _ checked, convertedDecls_emptyLinear p.declarations⟩
    have body := checkStraightBodyWithWork_budget projectPosition (fun _ => rfl) policy index p.ending
      LocatedStraightBinding.statement p.bindings size (by omega) declSize (by omega) fit count
    change view.locatedWithWork.cost + (8 * p.declarations.length +
      (1 + ((checkedDeclIndex (convertDeclarations p.declarations).result).2 +
      (checkStraightBodyWithWork projectPosition policy index p.ending LocatedStraightBinding.statement p.bindings).cost))) ≤ _
    omega

private theorem earlyOperand_safetyWidth (atom : Slice0.Atom) :
    (earlyOperand atom).safetyWidth = scalarAtomWidth atom := by
  cases atom <;> rfl

private theorem earlyExpression_safetyWidth (expr : Slice0.Expr) :
    earlyOperationWorkSize (.expression (earlyExpression expr)) ≤ scalarExpressionSize expr := by
  cases expr with
  | atom atom => exact Nat.zero_le _
  | add left right =>
    change (earlyOperand left).safetyWidth + (earlyOperand right).safetyWidth ≤ _
    rw [earlyOperand_safetyWidth, earlyOperand_safetyWidth]
    change scalarAtomWidth left + scalarAtomWidth right ≤
      1 + scalarAtomWidth left + scalarAtomWidth right
    omega

private theorem integratedExpression_safetyWidth (expr : StraightExpr) :
    earlyOperationWorkSize (.expression expr.integrated) ≤ straightExpressionSize expr := by
  cases expr with
  | scalar expr => exact earlyExpression_safetyWidth expr
  | move | construct => exact Nat.zero_le _

private theorem straightBinding_safetyWidth (binding : StraightBinding) :
    earlyOperationWorkSize (.expression binding.expression) ≤ straightBindingSize binding := by
  cases binding with
  | slice0 statement =>
    have smaller := earlyExpression_safetyWidth statement.e
    change earlyOperationWorkSize (.expression (earlyExpression statement.e)) ≤
      1 + variableWidth statement.x + scalarExpressionSize statement.e
    omega
  | bind binder ty expr =>
    have smaller := integratedExpression_safetyWidth expr
    change earlyOperationWorkSize (.expression expr.integrated) ≤
      1 + binder.workSize + ty.workSize + straightExpressionSize expr
    omega
  | destructure name expr => exact Nat.zero_le _

theorem AdmissionView.bindingSafetyWidth_le (view : AdmissionView) (binding : LocatedStraightBinding)
    (included : binding ∈ view.located.bindings) :
    earlyOperationWorkSize (.expression binding.statement.expression) ≤ view.workSize := by
  have tally := rowCost_le_total view.located.bindings locatedBindingSize binding included
  have expression := straightBinding_safetyWidth binding.statement
  change straightBindingSize binding.statement ≤ _ at tally
  unfold workSize
  omega

theorem AdmissionView.workSize_cardinalities (view : AdmissionView) :
    view.located.declarations.length + view.located.bindings.length ≤ view.workSize := by
  have declarations := length_le_total view.located.declarations declarationInputSize
    (fun row _ => by unfold declarationInputSize; omega)
  have bindings := length_le_total view.located.bindings locatedBindingSize
    (fun row _ => straightBindingSize_positive row.statement)
  unfold workSize
  omega

theorem AdmissionView.checkPositionsWithWork_count (view : AdmissionView) (policy : ArithmeticPolicy)
    {discharges : List Nat} (ran : (view.checkPositionsWithWork policy).result = .ok discharges) :
    discharges.length ≤ view.located.bindings.length := by
  simp only [checkPositionsWithWork, checkViewWork, WorkM.bind, locatedWithWork_result] at ran
  change (checkLocatedWork projectPosition view.located policy).result = _ at ran
  simp only [checkLocatedWork, WorkM.attach, WorkM.bind, WorkM.charge] at ran
  split at ran
  · contradiction
  · exact checkStraightBodyWithWork_dischargeCount projectPosition policy _ view.located.ending
      LocatedStraightBinding.statement view.located.bindings ran

end ConcreteSpec.StageInterface
