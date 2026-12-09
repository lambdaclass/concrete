import ConcreteSpec.StageInterface


namespace ConcreteSpec

/-- String equality compares contents only after the byte lengths agree.
The expected name therefore bounds the bytes compared on either side. -/
def nominalComparisonWork (left right : Name) : Nat :=
  min left.text.utf8ByteSize right.text.utf8ByteSize + 1

/-- The registered straight-line fragment declares only empty non-Copy
structs. Retain the novelty check's index for all subsequent lookups. -/
structure StraightDeclIndex where
  rows : Decls
  table : NameTrie Unit
  represents : table.Represents (rows.map StructDecl.name)
  emptyLinear : ∀ d ∈ rows, d.copy = false ∧ d.fields = []

instance : Coe StraightDeclIndex Decls := ⟨StraightDeclIndex.rows⟩

def findDeclWithWork (name : Name) (index : StraightDeclIndex) : WorkM (Option StructDecl) :=
  (NameTrie.lookupName name index.table).bind fun found =>
    pure (found.map (fun _ => ⟨name, false, []⟩))

theorem findDeclWithWork_result (decls : StraightDeclIndex) (name : Name) :
    (findDeclWithWork name decls).result = findDecl decls name := by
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
    simp only [findDeclWithWork, NameTrie.lookupName_result, WorkM.bind, Pure.pure, WorkM.pure]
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
    simp only [findDeclWithWork, NameTrie.lookupName_result, WorkM.bind, Pure.pure, WorkM.pure]
    cases key : (NameTrie.lookup (NameTrie.key name) decls.table).1 with
    | none => simp [key, present] at valid
    | some _ => simpa only [key, Option.map_some, Option.some.injEq] using exactRow.symm

theorem findDeclWithWork_bound (decls : StraightDeclIndex) (name : Name) :
    (findDeclWithWork name decls).cost ≤ 33 * name.text.utf8ByteSize + 1 := by
  have nodes := NameTrie.lookup_work_le (NameTrie.key name) decls.table
  rw [NameTrie.key_length] at nodes
  simp only [findDeclWithWork, NameTrie.lookupName_cost, WorkM.bind, Pure.pure, WorkM.pure]
  omega

def Ty.isCopyWithWork (_decls : StraightDeclIndex) (ty : Ty) : WorkM Bool :=
  (WorkM.charge 1).bind fun _ =>
    pure (match ty with | .scalar _ => true | .struct _ => false)

theorem Ty.isCopyWithWork_result (decls : StraightDeclIndex) (ty : Ty) :
    (ty.isCopyWithWork decls).result = ty.isCopy decls := by
  cases ty with
  | scalar => rfl
  | struct name =>
    simp only [isCopyWithWork, isCopy, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    cases found : findDecl decls name with
    | none => rfl
    | some declaration =>
      have included : declaration ∈ decls.rows :=
        List.mem_of_find?_eq_some found
      exact (decls.emptyLinear declaration included).1.symm

end ConcreteSpec

namespace ConcreteSpec.IndexedContext
open Admission (AtomTypeFailure Reason Fault)

private abbrev KeyFor (x : Var) := { key : PackedVar // key.identity = x }

private def AtomKey : Atom → Type
  | .copy x | .move x => KeyFor x
  | .int .. | .bool .. => Unit

private def prepareAtomKey (vars : PackedVars) : (atom : Atom) → WorkM (AtomKey atom)
  | .copy x | .move x => vars.resolve x
  | .int .. | .bool .. => pure ()

private def AtomKeys : List Atom → Type
  | [] => Unit
  | atom :: rest => AtomKey atom × AtomKeys rest

private def prepareAtomKeys (vars : PackedVars) : (atoms : List Atom) → WorkM (AtomKeys atoms)
  | [] => pure ()
  | atom :: rest => (prepareAtomKey vars atom).bind fun key =>
    (prepareAtomKeys vars rest).bind fun keys => pure (key, keys)

private def inspectBindingTypeWithWork (ctx : IndexedContext) (x : Var) (key : KeyFor x) :
    WorkM (Except AtomTypeFailure Ty) :=
  (ctx.lookupPackedWithWork key.val).bind fun found =>
    (WorkM.charge 1).bind fun _ =>
      pure (match found.map Entry.ty with
        | some ty => .ok ty
        | none => .error (.unbound x))

def inferAtomTypeWithWork (ctx : IndexedContext) : (atom : Atom) → AtomKey atom → WorkM (Except AtomTypeFailure Ty)
  | .int ty value, _ =>
    let width := value.natAbs.log2 + 1
    (WorkM.charge (4 * width + 4)).bind fun _ =>
      pure (if ty.inRange value then .ok (.scalar (.int ty)) else .error (.outOfRange ty value))
  | .bool _, _ => (WorkM.charge 1).bind fun _ => pure (.ok (.scalar .bool))
  | .copy x, key | .move x, key => inspectBindingTypeWithWork ctx x key

theorem inferAtomTypeWithWork_result (ctx : IndexedContext) (a : Atom) (key : AtomKey a) :
    (inferAtomTypeWithWork ctx a key).result = inferAtomType ctx a := by
  cases a with
  | int | bool => rfl
  | copy x | move x =>
    simp only [inferAtomTypeWithWork, inspectBindingTypeWithWork, WorkM.bind, WorkM.pure, Pure.pure,
      lookupPackedWithWork_result, key.property, inferAtomType]
    cases (ctx.lookup x).map Entry.ty <;> rfl

private def useBindingWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) (x : Var) (key : KeyFor x) (moved : Bool) :
    WorkM (Except Reason IndexedContext) :=
    (ctx.lookupPackedWithWork key.val).bind fun found =>
      match found with
      | none => (WorkM.charge 1).bind fun _ => pure (.error (.unknownBinding x))
      | some entry =>
        (WorkM.charge 2).bind fun _ =>
          if entry.live then
            (entry.ty.isCopyWithWork decls).bind fun copy =>
              if copy == moved then pure (.error (if moved then .moveOfCopy x else .copyOfLinear x))
              else (ctx.markPackedWithWork key.val moved entry).bind fun next => pure (.ok next)
          else pure (.error (.movedBinding x))

def useAtomWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) :
    (atom : Atom) → AtomKey atom → WorkM (Except Reason IndexedContext)
  | .int _ _, _ | .bool _, _ => (WorkM.charge 1).bind fun _ => pure (.ok ctx)
  | .copy x, key => useBindingWithWork decls ctx x key false
  | .move x, key => useBindingWithWork decls ctx x key true

theorem useAtomWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext)
    (atom : Atom) (key : AtomKey atom) :
    (useAtomWithWork decls ctx atom key).result = useAtom decls ctx atom := by
  cases atom with
  | int | bool => rfl
  | copy x | move x =>
    simp only [useAtomWithWork, useBindingWithWork, WorkM.bind, WorkM.charge,
      Pure.pure, WorkM.pure, lookupPackedWithWork_result, key.property, useAtom]
    cases found : ctx.lookup x with
    | none => rfl
    | some entry =>
      cases live : entry.live <;> cases copy : entry.ty.isCopy decls <;>
        simp [live, Ty.isCopyWithWork_result, copy, markPackedWithWork_result, key.property]

def readAtomsWithWork (decls : StraightDeclIndex) :
    (ctx : IndexedContext) → (slot : Nat) → (atoms : List Atom) → AtomKeys atoms →
      WorkM (Except Fault IndexedContext)
  | ctx, _, [], _ => pure (.ok ctx)
  | ctx, slot, atom :: rest, keys =>
    (useAtomWithWork decls ctx atom keys.1).bind fun checked =>
      (WorkM.charge 1).bind fun _ =>
        match checked with
        | .error reason => pure (.error (.operand slot, reason))
        | .ok next => readAtomsWithWork decls next (slot + 1) rest keys.2

theorem readAtomsWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext)
    (slot : Nat) (atoms : List Atom) (keys : AtomKeys atoms) :
    (readAtomsWithWork decls ctx slot atoms keys).result = readAtoms decls ctx slot atoms := by
  induction atoms generalizing ctx slot with
  | nil => rfl
  | cons atom rest ih =>
    simp only [readAtomsWithWork, WorkM.bind, WorkM.charge, Pure.pure,
      WorkM.pure, useAtomWithWork_result, readAtoms]
    cases useAtom decls ctx atom <;> simp [ih]

private def passWork {ε α β : Type} (ran : WorkM (Except ε α))
    (next : α → WorkM (Except ε β)) : WorkM (Except ε β) :=
  ran.bind fun result =>
    match result with
    | .error why => pure (.error why)
    | .ok value => next value

private theorem passWork_result {ε α β : Type} (ran : WorkM (Except ε α))
    (next : α → WorkM (Except ε β)) :
    (passWork ran next).result = ran.result.bind (fun value => (next value).result) := by
  simp only [passWork, WorkM.bind, Except.bind, Pure.pure, WorkM.pure]
  cases ran.result <;> rfl

private def passFault {ε ε' α : Type} (convert : ε → ε') (result : WorkM (Except ε α)) :
    WorkM (Except ε' α) :=
  result.bind fun value => pure (value.mapError convert)

open StageInterface (StraightExpr)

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

private abbrev ExprKeys (expr : StraightExpr) := AtomKeys (straightAtoms expr)

private def inferAddOperandWithWork (ctx : IndexedContext) (atom : Atom) (key : AtomKey atom) :
    WorkM (Except Reason IntTy) :=
  (inferAtomTypeWithWork ctx atom key).bind fun typed =>
    (WorkM.charge 1).bind fun _ =>
      pure (match typed with
        | .ok (.scalar (.int ty)) => .ok ty
        | .ok actual => .error (.additionOperandType atom (.wrongType actual))
        | .error cause => .error (.additionOperandType atom (.atomFailure cause)))

private theorem inferAddOperandWithWork_result (ctx : IndexedContext) (atom : Atom) (key : AtomKey atom) :
    (inferAddOperandWithWork ctx atom key).result = inferAddOperand ctx atom := by
  simp only [inferAddOperandWithWork, inferAtomTypeWithWork_result, inferAddOperand, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  cases inferAtomType ctx atom with
  | error => rfl
  | ok value =>
    cases value with
    | struct => rfl
    | scalar ty => cases ty <;> rfl


private def inferConstructWithWork (decls : StraightDeclIndex) (name : Name) : WorkM (Except Fault Ty) :=
  (findDeclWithWork name decls).bind fun found =>
    (WorkM.charge 2).bind fun _ =>
      pure (match found with
        | none => .error (.constructorName, .unknownStruct name)
        | some d =>
          match d.fields with
          | [] => .ok (.struct name)
          | field :: _ => .error (.operation, .missingStructField d.name field.1))

private theorem inferConstructWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext) (name : Name) :
    (inferConstructWithWork decls name).result = inferExprType decls ctx (.mk name []) := by
  simp only [inferConstructWithWork, findDeclWithWork_result, inferExprType, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  cases found : findDecl decls name with
  | none => rfl
  | some declaration =>
    cases fields : declaration.fields <;>
      simp [checkFields, firstRepeated?, rejectFound, checkFieldTypes, fields,
        Core.AList.lookup, Bind.bind, Except.bind]

private def inferStraightAtomWithWork (ctx : IndexedContext) (atom : Atom) (key : AtomKey atom) : WorkM (Except Fault Ty) :=
  passFault (fun
    | .unbound x => (.operand 0, .unknownBinding x)
    | .outOfRange ty n => (.operand 0, .literalOutOfRange ty n)) (inferAtomTypeWithWork ctx atom key)

private def inferStraightAddWithWork (ctx : IndexedContext) (left right : Atom)
    (leftKey : AtomKey left) (rightKey : AtomKey right) : WorkM (Except Fault Ty) :=
  passWork (passFault ((.operand 0, ·)) (inferAddOperandWithWork ctx left leftKey)) fun leftTy =>
    passWork (passFault ((.operand 1, ·)) (inferAddOperandWithWork ctx right rightKey)) fun rightTy =>
      (WorkM.charge 1).bind fun _ =>
        pure (if leftTy = rightTy then .ok (.scalar (.int leftTy))
          else .error (.operation, .additionTypeMismatch left right leftTy rightTy))

def inferStraightExprWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) :
    (expr : StraightExpr) → ExprKeys expr → WorkM (Except Fault Ty)
  | .scalar (.atom atom), keys => inferStraightAtomWithWork ctx atom.toCore keys.1
  | .scalar (.add left right), keys => inferStraightAddWithWork ctx left.toCore right.toCore keys.1 keys.2.1
  | .move x, keys => inferStraightAtomWithWork ctx (.move x) keys.1
  | .construct name, _ => inferConstructWithWork decls name

theorem inferStraightExprWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext)
    (expr : StraightExpr) (keys : ExprKeys expr) :
    (inferStraightExprWithWork decls ctx expr keys).result = inferExprType decls ctx expr.toCore := by
  cases expr with
  | scalar expr =>
    cases expr <;> simp [inferStraightExprWithWork, StraightExpr.toCore, Slice0.Expr.toCore,
      inferStraightAtomWithWork, inferStraightAddWithWork, inferExprType, passFault, passWork_result,
      inferAtomTypeWithWork_result, inferAddOperandWithWork_result, Bind.bind, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    all_goals rfl
  | move x =>
    simp only [inferStraightExprWithWork, StraightExpr.toCore, inferStraightAtomWithWork,
      inferExprType, passFault, inferAtomTypeWithWork_result, WorkM.bind, Pure.pure, WorkM.pure]
    rfl
  | construct name => exact inferConstructWithWork_result decls ctx name


private def knownAtomWithWork (ctx : IndexedContext) :
    (atom : Atom) → AtomKey atom → WorkM (Option Scalar)
  | .int ty value, _ => (WorkM.charge 1).bind fun _ => pure (some (.int ty value))
  | .bool value, _ => (WorkM.charge 1).bind fun _ => pure (some (.bool value))
  | .copy _, key =>
    (ctx.lookupPackedWithWork key.val).bind fun found =>
      (WorkM.charge 1).bind fun _ => pure (found.bind Entry.known)
  | .move _, _ => (WorkM.charge 1).bind fun _ => pure none

private theorem knownAtomWithWork_result (ctx : IndexedContext) (atom : Atom) (key : AtomKey atom) :
    (knownAtomWithWork ctx atom key).result = knownAtom ctx atom := by
  cases atom with
  | int | bool | move => rfl
  | copy => simp [knownAtomWithWork, knownAtom, lookupPackedWithWork_result, key.property,
      WorkM.bind, Pure.pure, WorkM.pure]

private def knownAddWithWork (ctx : IndexedContext) (left right : Atom)
    (leftKey : AtomKey left) (rightKey : AtomKey right) : WorkM (Option Scalar) :=
  (knownAtomWithWork ctx left leftKey).bind fun l =>
    (knownAtomWithWork ctx right rightKey).bind fun r =>
      (WorkM.charge 1).bind fun _ =>
        match l, r with
        | some (.int ty a), some (.int other b) =>
          let width := a.natAbs.log2 + b.natAbs.log2 + 2
          (WorkM.charge (16 * width)).bind fun _ =>
            pure (if ty = other ∧ ty.inRange (a + b) = true then some (.int ty (a + b)) else none)
        | _, _ => pure none

private theorem knownAddWithWork_result (ctx : IndexedContext) (left right : Atom)
    (leftKey : AtomKey left) (rightKey : AtomKey right) :
    (knownAddWithWork ctx left right leftKey rightKey).result = knownExpr ctx (.add left right) := by
  simp only [knownAddWithWork, knownAtomWithWork_result, knownExpr, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  cases knownAtom ctx left with
  | none => rfl
  | some value =>
    cases value with
    | bool => rfl
    | int =>
      cases knownAtom ctx right with
      | none => rfl
      | some value => cases value <;> rfl

def knownStraightExprWithWork (ctx : IndexedContext) : (expr : StraightExpr) → ExprKeys expr → WorkM (Option Scalar)
  | .scalar (.atom atom), keys => knownAtomWithWork ctx atom.toCore keys.1
  | .scalar (.add left right), keys => knownAddWithWork ctx left.toCore right.toCore keys.1 keys.2.1
  | .move _, _ | .construct _, _ => (WorkM.charge 1).bind fun _ => pure none

theorem knownStraightExprWithWork_result (ctx : IndexedContext) (expr : StraightExpr) (keys : ExprKeys expr) :
    (knownStraightExprWithWork ctx expr keys).result = knownExpr ctx expr.toCore := by
  cases expr with
  | scalar scalar =>
    cases scalar <;>
      simp [knownStraightExprWithWork, StraightExpr.toCore, Slice0.Expr.toCore, knownExpr,
        knownAtomWithWork_result, knownAddWithWork_result]
    all_goals rfl
  | move | construct => rfl

private def fieldsOfBindingWithWork (ctx : IndexedContext) (x : Var) (key : KeyFor x) :
    WorkM (List (Name × Option Scalar)) :=
  (ctx.lookupPackedWithWork key.val).bind fun found =>
    (WorkM.charge 1).bind fun _ => pure ((found.map Entry.kfields).getD [])

def knownStraightFieldsWithWork (ctx : IndexedContext) : (expr : StraightExpr) → ExprKeys expr → WorkM (List (Name × Option Scalar))
  | .scalar (.atom (.var x)), keys | .move x, keys => fieldsOfBindingWithWork ctx x keys.1
  | _, _ => (WorkM.charge 1).bind fun _ => pure []

theorem knownStraightFieldsWithWork_result (ctx : IndexedContext) (expr : StraightExpr) (keys : ExprKeys expr) :
    (knownStraightFieldsWithWork ctx expr keys).result = knownFields ctx expr.toCore := by
  cases expr with
  | scalar scalar =>
    cases scalar with
    | add => rfl
    | atom atom =>
      cases atom with
      | lit => rfl
      | var x =>
        simp only [knownStraightFieldsWithWork, fieldsOfBindingWithWork, lookupPackedWithWork_result, keys.1.property,
          StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, knownFields, knownFieldsAtom, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
        cases ctx.lookup x <;> rfl
  | construct => rfl
  | move x =>
    simp only [knownStraightFieldsWithWork, fieldsOfBindingWithWork, lookupPackedWithWork_result, keys.1.property,
      StraightExpr.toCore, knownFields, knownFieldsAtom, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    cases ctx.lookup x <;> rfl

private def atomBoundsWithWork (ctx : IndexedContext) : (atom : Atom) → AtomKey atom → WorkM (Option (IntTy × Int × Int))
  | .int ty n, _ => (WorkM.charge 1).bind fun _ => pure (some (ty, n, n))
  | .bool _, _ | .move _, _ => (WorkM.charge 1).bind fun _ => pure none
  | .copy _, key =>
    (ctx.lookupPackedWithWork key.val).bind fun found =>
      (WorkM.charge 1).bind fun _ =>
        pure (match found with
          | some entry => match entry.ty, entry.known with
            | .scalar (.int ty), some (.int _ n) => some (ty, n, n)
            | .scalar (.int ty), _ => some (ty, ty.min, ty.max)
            | _, _ => none
          | none => none)

private theorem atomBoundsWithWork_result (ctx : IndexedContext) (atom : Atom) (key : AtomKey atom) :
    (atomBoundsWithWork ctx atom key).result = atomBounds ctx atom := by
  cases atom with
  | int | bool | move => rfl
  | copy =>
    simp only [atomBoundsWithWork, atomBounds, lookupPackedWithWork_result, key.property,
      WorkM.bind, Pure.pure, WorkM.pure]
    rfl

private def permitsAdditionWithWork (ctx : IndexedContext) (left right : Atom)
    (leftKey : AtomKey left) (rightKey : AtomKey right) : WorkM Bool :=
  (atomBoundsWithWork ctx left leftKey).bind fun l =>
    (atomBoundsWithWork ctx right rightKey).bind fun r =>
      (WorkM.charge 1).bind fun _ =>
        match l, r with
        | some (ty, a, b), some (other, c, d) =>
          let width := a.natAbs.log2 + b.natAbs.log2 + c.natAbs.log2 + d.natAbs.log2 + 4
          (WorkM.charge (16 * width)).bind fun _ =>
            pure (decide (ty = other ∧ ty.min ≤ a + c ∧ b + d ≤ ty.max))
        | _, _ => pure false

private theorem permitsAdditionWithWork_result (ctx : IndexedContext) (left right : Atom)
    (leftKey : AtomKey left) (rightKey : AtomKey right) :
    (permitsAdditionWithWork ctx left right leftKey rightKey).result = admitted ctx (.add left right) := by
  simp only [permitsAdditionWithWork, atomBoundsWithWork_result, admitted, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  cases atomBounds ctx left <;> cases atomBounds ctx right <;> rfl

def permitsStraightWithWork (policy : ArithmeticPolicy) (ctx : IndexedContext) :
    (expr : StraightExpr) → ExprKeys expr → WorkM Bool
  | .scalar (.add left right), keys =>
    match policy with
    | .static => permitsAdditionWithWork ctx left.toCore right.toCore keys.1 keys.2.1
    | .runtime => (WorkM.charge 1).bind fun _ => pure true
  | _, _ => (WorkM.charge 1).bind fun _ => pure true

theorem permitsStraightWithWork_result (policy : ArithmeticPolicy) (ctx : IndexedContext)
    (expr : StraightExpr) (keys : ExprKeys expr) :
    (permitsStraightWithWork policy ctx expr keys).result = permits policy ctx expr.toCore := by
  cases policy <;> cases expr with
  | scalar scalar =>
    cases scalar <;>
      simp [permitsStraightWithWork, permits, StraightExpr.toCore, Slice0.Expr.toCore,
        permitsAdditionWithWork_result, admitted, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    all_goals rfl
  | move | construct => rfl

private def tyComparisonWork (left right : Ty) : Nat :=
  match left, right with
  | .struct a, .struct b => nominalComparisonWork a b
  | _, _ => 1

def requireStraightTypeWithWork (decls : StraightDeclIndex) (ctx : IndexedContext) (expected : Ty)
    (expr : StraightExpr) (keys : ExprKeys expr) : WorkM (Except Fault Unit) :=
  passWork (inferStraightExprWithWork decls ctx expr keys) fun actual =>
    (WorkM.charge (tyComparisonWork actual expected)).bind fun _ =>
      pure (if actual = expected then .ok ()
        else .error (expr.toCore.resultLocus, .expressionType expected actual))

theorem requireStraightTypeWithWork_result (decls : StraightDeclIndex) (ctx : IndexedContext) (expected : Ty)
    (expr : StraightExpr) (keys : ExprKeys expr) :
    (requireStraightTypeWithWork decls ctx expected expr keys).result = requireExprType decls ctx expected expr.toCore := by
  simp [requireStraightTypeWithWork, passWork_result, inferStraightExprWithWork_result,
    requireExprType, Bind.bind, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]

def checkStraightExprWithWork (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext)
    (ty : Ty) (expr : StraightExpr) (keys : ExprKeys expr) : WorkM (Except Fault IndexedContext) :=
    passWork (requireStraightTypeWithWork decls ctx ty expr keys) fun _ =>
      passWork (readAtomsWithWork decls ctx 0 (straightAtoms expr) keys) fun next =>
        (permitsStraightWithWork policy ctx expr keys).bind fun permits =>
          pure (if permits then .ok next else .error (.operation, .additionOverflowUnproven))

theorem checkStraightExprWithWork_result (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) (keys : ExprKeys expr) :
    (checkStraightExprWithWork policy decls ctx ty expr keys).result =
      checkStmtExprWith policy decls ctx ty expr.toCore := by
  simp [checkStraightExprWithWork, passWork_result, straightAtoms_result,
    requireStraightTypeWithWork_result, readAtomsWithWork_result, permitsStraightWithWork_result,
    checkStmtExprWith, Bind.bind, WorkM.bind, Pure.pure, WorkM.pure]


open StageInterface (StraightBinding StraightEnd)

private def checkNamedBindingWithWork (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext)
    (x : Var) (ty : Ty) (expr : StraightExpr) : WorkM (Except Fault IndexedContext) :=
  (vars.resolve x).bind fun key =>
    (ctx.lookupPackedWithWork key.val).bind fun found =>
      (WorkM.charge 1).bind fun _ =>
        if found.isSome then pure (.error (.binder, .duplicateBinding x))
        else
          (prepareAtomKeys vars (straightAtoms expr)).bind fun keys =>
          passWork (checkStraightExprWithWork policy decls ctx ty expr keys) fun next =>
            (knownStraightExprWithWork ctx expr keys).bind fun value =>
              (knownStraightFieldsWithWork ctx expr keys).bind fun fields =>
                (next.bindPackedWithWork key.val
                  { ty := ty, live := true, used := false, known := value, kfields := fields }).bind fun bound =>
                    (WorkM.charge 1).bind fun _ => pure (.ok bound)

private theorem checkNamedBindingWithWork_result (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (x : Var) (ty : Ty) (expr : StraightExpr) :
    (checkNamedBindingWithWork vars policy decls ctx x ty expr).result =
      checkStmtWith policy decls ctx (.let_ (.name x) ty expr.toCore) := by
  simp only [checkNamedBindingWithWork, lookupPackedWithWork_result, (vars.resolve x).result.property, checkStmtWith, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  by_cases absent : ctx.lookup x = none <;>
    simp [absent, Option.isSome_iff_ne_none, passWork_result, checkStraightExprWithWork_result, knownStraightExprWithWork_result,
      knownStraightFieldsWithWork_result, bindPackedWithWork_result, (vars.resolve x).result.property, Bind.bind, Except.bind]

private def checkWildBindingWithWork (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext)
    (ty : Ty) (expr : StraightExpr) : WorkM (Except Fault IndexedContext) :=
  (prepareAtomKeys vars (straightAtoms expr)).bind fun keys =>
    passWork (checkStraightExprWithWork policy decls ctx ty expr keys) fun next =>
    (ty.isCopyWithWork decls).bind fun copy =>
      (WorkM.charge 1).bind fun _ =>
        pure (if copy then .ok next else .error (.binder, .discardLinear ty))

private theorem checkWildBindingWithWork_result (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) :
    (checkWildBindingWithWork vars policy decls ctx ty expr).result =
      checkStmtWith policy decls ctx (.let_ .wild ty expr.toCore) := by
  simp [checkWildBindingWithWork, passWork_result, checkStraightExprWithWork_result,
    Ty.isCopyWithWork_result, checkStmtWith, Bind.bind, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]

private def checkDestructureWithWork (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext)
    (name : Name) (expr : StraightExpr) : WorkM (Except Fault IndexedContext) :=
  (prepareAtomKeys vars (straightAtoms expr)).bind fun keys =>
    passWork (checkStraightExprWithWork policy decls ctx (.struct name) expr keys) fun next =>
    (findDeclWithWork name decls).bind fun found =>
      (WorkM.charge 2).bind fun _ =>
        pure (match found with
          | none => .error (.binder, .unknownStruct name)
          | some declaration =>
            match declaration.fields with
            | [] => .ok next
            | field :: _ => .error (.binder, .missingPatternField declaration.name field.1))

private theorem checkDestructureWithWork_result (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (name : Name) (expr : StraightExpr) :
    (checkDestructureWithWork vars policy decls ctx name expr).result =
      checkStmtWith policy decls ctx (.letStruct name [] expr.toCore) := by
  simp only [checkDestructureWithWork, passWork_result, checkStraightExprWithWork_result,
    findDeclWithWork_result, checkStmtWith, Bind.bind, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  cases checkStmtExprWith policy decls ctx (.struct name) expr.toCore
  · rfl
  · cases found : findDecl decls name with
    | none => rfl
    | some declaration =>
      cases fields : declaration.fields <;>
        simp [Bind.bind, Except.bind, Except.mapError, checkPattern, checkPatternBinders, patNames,
          firstRepeated?, rejectFound, fields, Core.AList.lookup, bindPat]

def checkStraightBindingWithWork (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex) (ctx : IndexedContext) :
    StraightBinding → WorkM (Except Fault IndexedContext)
  | .slice0 stmt => checkNamedBindingWithWork vars policy decls ctx stmt.x (.scalar (.int .u8)) (.scalar stmt.e)
  | .bind (.name x) ty expr => checkNamedBindingWithWork vars policy decls ctx x ty.toCore expr
  | .bind .wild ty expr => checkWildBindingWithWork vars policy decls ctx ty.toCore expr
  | .destructure name expr => checkDestructureWithWork vars policy decls ctx name expr

theorem checkStraightBindingWithWork_result (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (binding : StraightBinding) :
    (checkStraightBindingWithWork vars policy decls ctx binding).result =
      checkStmtWith policy decls ctx binding.toCore := by
  cases binding with
  | slice0 statement =>
    exact checkNamedBindingWithWork_result vars policy decls ctx statement.x (.scalar (.int .u8))
      (.scalar statement.e)
  | bind binder ty expr =>
    cases binder
    · exact checkNamedBindingWithWork_result vars policy decls ctx _ ty.toCore expr
    · exact checkWildBindingWithWork_result vars policy decls ctx ty.toCore expr
  | destructure name expr => exact checkDestructureWithWork_result vars policy decls ctx name expr

private def checkFinishRow (decls : StraightDeclIndex) (atReturn : Bool)
    (x : Var) (entry : Entry) : WorkM (Sum (Except Reason Unit) Unit) :=
  (if atReturn then entry.ty.isCopyWithWork decls else pure true).bind fun copy =>
    (WorkM.charge 1).bind fun _ =>
      if atReturn && !copy && entry.live then pure (.inl (.error (.liveLinearBinding x)))
      else if entry.used then pure (.inr ())
      else pure (.inl (.error (.unusedBinding x)))

private def finishRowsWithWork (decls : StraightDeclIndex) (atReturn : Bool)
    (rows : Ctx) (work : WorkM Unit) : WorkM (Except Reason Unit) :=
  work.bind fun _ =>
    WorkM.loop (fun _ (x, entry) _ => checkFinishRow decls atReturn x entry)
      (fun _ => pure (.ok ())) () rows

private theorem finishRowsWithWork_cons (decls : StraightDeclIndex) (atReturn : Bool)
    (x : Var) (entry : Entry) (rest : Ctx) (work : WorkM Unit) :
    finishRowsWithWork decls atReturn ((x, entry) :: rest) work =
      work.bind fun _ =>
        (if atReturn then entry.ty.isCopyWithWork decls else pure true).bind fun copy =>
          (WorkM.charge 1).bind fun _ =>
            if atReturn && !copy && entry.live then pure (.error (.liveLinearBinding x))
            else if entry.used then finishRowsWithWork decls atReturn rest (pure ())
            else pure (.error (.unusedBinding x)) := by
  simp only [finishRowsWithWork, WorkM.loop_cons, checkFinishRow, WorkM.bind, WorkM.charge,
    Pure.pure, WorkM.pure, Nat.zero_add]
  by_cases live : (atReturn &&
      !(if atReturn then entry.ty.isCopyWithWork decls else pure true).result && entry.live) = true
  · simp only [Pure.pure, WorkM.pure] at live
    simp [live]
  · simp only [Pure.pure, WorkM.pure] at live
    by_cases used : entry.used = true <;> simp [live, used, Nat.add_assoc]

private theorem finishRowsWithWork_result (decls : StraightDeclIndex) (atReturn : Bool) (ctx : Ctx)
    (work : WorkM Unit) :
    (finishRowsWithWork decls atReturn ctx work).result = finishChecks decls atReturn ctx := by
  induction ctx generalizing work with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨x, entry⟩ := row
    cases atReturn <;> cases used : entry.used <;> cases live : entry.live <;>
      cases copy : entry.ty.isCopy decls <;>
      simp [finishRowsWithWork_cons, finishChecks, WorkM.bind, WorkM.charge,
        Pure.pure, WorkM.pure, Ty.isCopyWithWork_result, used, live, copy, ih]

private def finishIndexedWithWork (decls : StraightDeclIndex) (atReturn : Bool) (ctx : IndexedContext) :
    WorkM (Except Fault Unit) :=
  passFault ((.operation, ·))
    (ctx.snapshotWithWork.bind fun rows => finishRowsWithWork decls atReturn rows (pure ()))

private theorem finishIndexedWithWork_result (decls : StraightDeclIndex) (atReturn : Bool) (ctx : IndexedContext) :
    (finishIndexedWithWork decls atReturn ctx).result =
      (finishChecks decls atReturn ctx.snapshot).mapError ((.operation, ·)) := by
  simp [finishIndexedWithWork, passFault, WorkM.bind, finishRowsWithWork_result, snapshot, Pure.pure, WorkM.pure]

def checkStraightEndWithWork (vars : PackedVars) (decls : StraightDeclIndex) (ctx : IndexedContext) :
    StraightEnd → WorkM (Except Fault Unit)
  | .abort => finishIndexedWithWork decls false ctx
  | .ret atom _ =>
    (prepareAtomKey vars atom.toCore).bind fun key =>
      passWork (requireStraightTypeWithWork decls ctx (.scalar (.int .u8)) (.scalar (.atom atom)) (key, ())) fun _ =>
        passWork (passFault ((.operand 0, ·)) (useAtomWithWork decls ctx atom.toCore key)) fun next =>
          finishIndexedWithWork decls true next

theorem checkStraightEndWithWork_result (vars : PackedVars) (decls : StraightDeclIndex) (ctx : IndexedContext) (ending : StraightEnd)
    (site : Core.SiteId) :
    (checkStraightEndWithWork vars decls ctx ending).result = checkEnd decls ctx (ending.toCore site) := by
  cases ending with
  | abort => exact finishIndexedWithWork_result decls false ctx
  | ret atom span =>
    have typed := requireStraightTypeWithWork_result decls ctx (.scalar (.int .u8)) (.scalar (.atom atom))
      ((prepareAtomKey vars atom.toCore).result, ())
    simp only [checkStraightEndWithWork, StraightEnd.toCore, passWork_result, passFault,
      useAtomWithWork_result, finishIndexedWithWork_result, checkEnd, Bind.bind, WorkM.bind, Pure.pure, WorkM.pure]
    rw [typed]
    rfl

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

private def checkStraightRowsWithWork {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding)
    (rows : List α) (ctx : IndexedContext) (position : Nat) (pending : List PendingDischarge)
    (work : WorkM Unit) : WorkM (Except Refusal (List β)) :=
  work.bind fun _ =>
    WorkM.loop
      (fun (ctx, position, pending) row _ =>
        let binding := bindingOf row
        (checkStraightBindingWithWork vars policy decls ctx binding).bind fun checked =>
          (WorkM.charge 1).bind fun _ =>
            match checked with
            | .error (locus, reason) => pure (.inl (.error (.atPosition position locus reason)))
            | .ok next =>
              let pending := match pendingDischarge ctx position policy binding.toCore with
                | some item => item :: pending
                | none => pending
              pure (.inr (next, position + 1, pending)))
      (fun (ctx, position, pending) =>
        (checkStraightEndWithWork vars decls ctx ending).bind fun checked =>
          (WorkM.charge 1).bind fun _ =>
            match checked with
            | .error (locus, reason) => pure (.error (.atPosition position locus reason))
            | .ok () =>
              (emitPendingWithWork emit pending (pure [])).bind fun rows => pure (.ok rows))
      (ctx, position, pending) rows

private theorem checkStraightRowsWithWork_nil {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding)
    (ctx : IndexedContext) (position : Nat) (pending : List PendingDischarge) (work : WorkM Unit) :
    checkStraightRowsWithWork vars emit policy decls ending bindingOf [] ctx position pending work =
      work.bind fun _ =>
        (checkStraightEndWithWork vars decls ctx ending).bind fun checked =>
          (WorkM.charge 1).bind fun _ =>
            match checked with
            | .error (locus, reason) => pure (.error (.atPosition position locus reason))
            | .ok () =>
              (emitPendingWithWork emit pending (pure [])).bind fun rows => pure (.ok rows) := by
  simp only [checkStraightRowsWithWork, WorkM.loop_nil]

private theorem checkStraightRowsWithWork_cons {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (row : α)
    (rest : List α) (ctx : IndexedContext) (position : Nat) (pending : List PendingDischarge)
    (work : WorkM Unit) :
    checkStraightRowsWithWork vars emit policy decls ending bindingOf (row :: rest) ctx position pending work =
      let binding := bindingOf row
      work.bind fun _ =>
        (checkStraightBindingWithWork vars policy decls ctx binding).bind fun checked =>
          (WorkM.charge 1).bind fun _ =>
            match checked with
            | .error (locus, reason) => pure (.error (.atPosition position locus reason))
            | .ok next =>
              let pending := match pendingDischarge ctx position policy binding.toCore with
                | some item => item :: pending
                | none => pending
              checkStraightRowsWithWork vars emit policy decls ending bindingOf rest next
                (position + 1) pending (pure ()) := by
  simp only [checkStraightRowsWithWork, WorkM.loop_cons, WorkM.bind, WorkM.charge,
    Pure.pure, WorkM.pure, Nat.zero_add]
  cases (checkStraightBindingWithWork vars policy decls ctx (bindingOf row)).result with
  | error fault => cases fault; simp
  | ok next => simp [Nat.add_assoc]

private theorem checkStraightRowsWithWork_result {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (project : Discharge → β) (projects : ∀ row, (emit row).result = project row.toDischarge) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) (site : Core.SiteId) {α : Type} (bindingOf : α → StraightBinding)
    (rows : List α) (ctx : IndexedContext)
    (position : Nat) (pending : List PendingDischarge) (work : WorkM Unit) :
    (checkStraightRowsWithWork vars emit policy decls ending bindingOf rows ctx position pending work).result =
      (checkCoreBodyWith policy decls ctx position (rows.map (StraightBinding.toCore ∘ bindingOf))
        (ending.toCore site)).map (fun rows =>
          (pending.map (fun item => (emit item).result)).reverse ++ rows.map project) := by
  induction rows generalizing ctx position pending work with
  | nil =>
    simp only [checkStraightRowsWithWork_nil, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, checkStraightEndWithWork_result _ _ _ _ site, List.map_nil,
      checkCoreBodyWith]
    cases checkEnd decls ctx (ending.toCore site) with
    | error fault => cases fault; rfl
    | ok result =>
      cases result
      simp [emitPendingWithWork_result, Except.map]
  | cons row rest ih =>
    simp only [checkStraightRowsWithWork_cons, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, checkStraightBindingWithWork_result, List.map_cons, Function.comp_apply,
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

def checkStraightBodyWithWork {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α) :
    WorkM (Except Refusal (List β)) :=
  checkStraightRowsWithWork vars emit policy decls ending bindingOf rows .empty 0 [] (pure ())

theorem checkStraightBodyWithWork_result {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (project : Discharge → β) (projects : ∀ row, (emit row).result = project row.toDischarge) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) (site : Core.SiteId) {α : Type} (bindingOf : α → StraightBinding) (rows : List α) :
    (checkStraightBodyWithWork vars emit policy decls ending bindingOf rows).result =
      (checkCoreBodyWith policy decls .empty 0
        (rows.map (StraightBinding.toCore ∘ bindingOf)) (ending.toCore site)).map (List.map project) := by
  have result := checkStraightRowsWithWork_result vars emit project projects policy decls ending site bindingOf rows .empty 0 [] (pure ())
  simp only [List.map_nil, List.reverse_nil, List.nil_append, checkStraightBodyWithWork] at result ⊢
  rw [result]

private theorem dischargeCount_rows {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding)
    (rows : List α) (ctx : IndexedContext) (position : Nat) (pending : List PendingDischarge)
    (work : WorkM Unit) {discharges : List β}
    (ran : (checkStraightRowsWithWork vars emit policy decls ending bindingOf rows ctx position pending work).result =
      .ok discharges) :
    discharges.length ≤ pending.length + rows.length := by
  induction rows generalizing ctx position pending work with
  | nil =>
    simp only [checkStraightRowsWithWork_nil, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at ran
    split at ran
    · contradiction
    · simp only [Except.ok.injEq, emitPendingWithWork_result, List.append_nil] at ran
      subst discharges
      simp
  | cons row rest ih =>
    simp only [checkStraightRowsWithWork_cons, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at ran
    split at ran
    · contradiction
    · have count := ih _ _ _ _ ran
      cases issued : pendingDischarge ctx position policy (bindingOf row).toCore <;>
        simp [issued] at count ⊢ <;> omega

theorem checkStraightBodyWithWork_dischargeCount {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α)
    {discharges : List β}
    (ran : (checkStraightBodyWithWork vars emit policy decls ending bindingOf rows).result = .ok discharges) :
    discharges.length ≤ rows.length := by
  simpa only [List.length_nil, Nat.zero_add] using
    dischargeCount_rows vars emit policy decls ending bindingOf rows .empty 0 [] (pure ()) ran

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

private def checkedDeclIndex (decls : Decls) : WorkM (Except Refusal (NameTrie Unit)) :=
  NameTrie.indexDeclarationsWork StructDecl.name (fun index d => .duplicateStructName index d.name)
    checkDeclarationWork .empty 0 decls

private theorem checkedDeclIndex_represents (decls : Decls) {table : NameTrie Unit}
    (checked : (checkedDeclIndex decls).result = .ok table) :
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

private def checkLocatedWork {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (located : StraightProgram) (policy : ArithmeticPolicy) : WorkM (Except Refusal (List β)) :=
  WorkM.bind (convertDeclarations located.declarations).attach fun ⟨declarations, converted⟩ =>
    WorkM.bind (WorkM.charge 1) fun _ =>
      (checkedDeclIndex declarations).attach.bind fun ⟨validated, checked⟩ =>
        match validated with
        | .error refusal => pure (.error refusal)
        | .ok table =>
          let index : StraightDeclIndex := ⟨declarations, table, checkedDeclIndex_represents _ checked,
            converted ▸ convertedDecls_emptyLinear located.declarations⟩
          checkStraightBodyWithWork vars emit policy index located.ending
            LocatedStraightBinding.statement located.bindings

private def checkViewWork {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (view : AdmissionView) (policy : ArithmeticPolicy) : WorkM (Except Refusal (List β)) :=
  WorkM.bind view.locatedWithWork fun located => checkLocatedWork vars emit located policy

private def projectPosition (row : PendingDischarge) : WorkM Nat :=
  pure row.position

private def projectDischarge (row : PendingDischarge) : WorkM Admission.Discharge := do
  let snapshot ← row.context.snapshotWithWork
  WorkM.charge 1
  pure ⟨row.position, row.type, row.left, row.right, snapshot⟩

/-- Positions are all the registered emission and static entries consume. -/
def AdmissionView.checkPositionsWithWork (view : AdmissionView) (policy : ArithmeticPolicy)
    (vars : PackedVars := .empty) :
    WorkM (Except Refusal (List Nat)) :=
  checkViewWork vars projectPosition view policy

/-- The proof-facing issuer uses the same traversal and projects full contexts. -/
def AdmissionView.checkIndexedWithWork (view : AdmissionView) (policy : ArithmeticPolicy) :
    Except Refusal (List Admission.Discharge) × Nat :=
  let checked := checkViewWork .empty projectDischarge view policy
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

private theorem checkViewWork_result {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (project : Admission.Discharge → β) (projects : ∀ row, (emit row).result = project row.toDischarge)
    (view : AdmissionView) (policy : ArithmeticPolicy) :
    (checkViewWork vars emit view policy).result =
      (checkProgramIndexed policy view.program).map (List.map project) := by
  let rows := view.located.declarations
  let decls := (convertDeclarations rows).result
  have ref : checkDecls decls = ((checkedDeclIndex decls).result.map (fun _ => ())) := rfl
  simp only [checkViewWork, WorkM.bind, AdmissionView.locatedWithWork_result]
  change (checkLocatedWork vars emit view.located policy).result = _
  simp only [checkLocatedWork, WorkM.attach, WorkM.bind, WorkM.charge,
    checkProgramIndexed, coreProgram_shape]
  rw [← convertDeclarations_result, ref]
  dsimp only [decls, rows] at *
  split
  · rename_i refusal _ same _
    simp only [same, Except.map, Pure.pure, WorkM.pure]
  · rename_i table _ same _
    simp only [same, Except.map,
      checkStraightBodyWithWork_result vars emit project projects _ _ _ ⟨view.located.bindings.length⟩]

theorem AdmissionView.checkIndexedWithWork_result (view : AdmissionView) (policy : ArithmeticPolicy) :
    (view.checkIndexedWithWork policy).1 = checkProgramIndexed policy view.program := by
  change (checkViewWork .empty projectDischarge view policy).result = _
  rw [checkViewWork_result .empty projectDischarge id (fun _ => rfl)]
  cases checkProgramIndexed policy view.program <;> simp [Except.map]

theorem AdmissionView.checkPositionsWithWork_result (view : AdmissionView) (policy : ArithmeticPolicy)
    (vars : PackedVars := .empty) :
    (view.checkPositionsWithWork policy vars).result =
      (checkProgramIndexed policy view.program).map (List.map Admission.Discharge.position) :=
  checkViewWork_result vars projectPosition Admission.Discharge.position (fun _ => rfl) view policy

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

private def ContextKnown (ctx : IndexedContext) : Prop :=
  ∀ x entry, ctx.lookup x = some entry → knownWidth entry.known ≤ 65

private theorem ContextKnown.empty : ContextKnown .empty := by
  intro x entry found
  rw [lookup_empty] at found
  contradiction

private theorem ContextKnown.mark {ctx : IndexedContext} (known : ContextKnown ctx)
    {x : Var} {entry : Entry} (found : ctx.lookup x = some entry) (moved : Bool) :
    ContextKnown (ctx.mark x moved entry) := by
  intro q result looked
  rw [lookup_mark] at looked
  by_cases same : q = x
  · rw [ite_eq_left same] at looked
    cases looked
    exact known x entry found
  · rw [ite_eq_right same] at looked
    exact known q result looked

private theorem ContextKnown.bind {ctx : IndexedContext} (known : ContextKnown ctx)
    {x : Var} {entry : Entry} (fits : knownWidth entry.known ≤ 65) :
    ContextKnown (ctx.bind x entry) := by
  intro q result looked
  rw [lookup_bind] at looked
  by_cases same : q = x
  · rw [ite_eq_left same] at looked
    cases looked
    exact fits
  · rw [ite_eq_right same] at looked
    exact known q result looked

private theorem knownStraight_width (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (ty : Ty) (expr : StraightExpr) (keys : ExprKeys expr) (known : ContextKnown ctx)
    (checked : (checkStraightExprWithWork policy decls ctx ty expr keys).result = .ok next) :
    knownWidth (knownStraightExprWithWork ctx expr keys).result ≤ 65 := by
  rw [knownStraightExprWithWork_result]
  cases expr with
  | move | construct => exact (by decide : 1 ≤ 65)
  | scalar scalar =>
    cases scalar with
    | atom atom =>
      cases atom with
      | lit value =>
        rw [checkStraightExprWithWork_result] at checked
        simp only [checkStmtExprWith, requireExprType, StraightExpr.toCore, Slice0.Expr.toCore,
          Slice0.Atom.toCore, inferExprType, inferAtomType, Bind.bind] at checked
        by_cases valid : IntTy.inRange .u8 (value : Int) = true
        · exact intRangeWidth .u8 _ valid
        · simp [valid, Except.mapError, Except.bind] at checked
      | var x =>
        simp only [StageInterface.StraightExpr.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore,
          knownExpr, knownAtom]
        cases found : ctx.lookup x with
        | none => decide
        | some entry => exact known x entry found
    | add left right =>
      simp only [StageInterface.StraightExpr.toCore, Slice0.Expr.toCore, knownExpr]
      split
      · split
        · rename_i lt a rt b _ _ admitted
          exact intRangeWidth lt (a + b) admitted.2
        · decide
      · decide

private theorem useAtom_preserves (decls : StraightDeclIndex) (ctx next : IndexedContext) (atom : Atom)
    (known : ContextKnown ctx)
    (ran : useAtom decls ctx atom = .ok next) : ContextKnown next ∧ next.order = ctx.order := by
  cases atom with
  | int | bool =>
    cases ran
    exact ⟨known, rfl⟩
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
          exact ⟨known.mark found _, mark_order ctx x _ entry⟩
      · contradiction

private theorem readAtoms_preserves (decls : StraightDeclIndex) (ctx next : IndexedContext) (slot : Nat)
    (atoms : List Atom) (known : ContextKnown ctx)
    (ran : readAtoms decls ctx slot atoms = .ok next) : ContextKnown next ∧ next.order = ctx.order := by
  induction atoms generalizing ctx slot with
  | nil =>
    cases ran
    exact ⟨known, rfl⟩
  | cons atom rest ih =>
    simp only [readAtoms] at ran
    split at ran
    · rename_i intermediate checked
      obtain ⟨stillSized, same⟩ := useAtom_preserves decls ctx intermediate atom known checked
      obtain ⟨done, order⟩ := ih intermediate (slot + 1) stillSized ran
      exact ⟨done, order.trans same⟩
    · contradiction

private theorem checkStraightExpr_preserves (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (ty : Ty) (expr : StraightExpr) (keys : ExprKeys expr)
    (known : ContextKnown ctx)
    (ran : (checkStraightExprWithWork policy decls ctx ty expr keys).result = .ok next) :
    ContextKnown next ∧ next.order = ctx.order := by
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
        exact readAtoms_preserves decls ctx next 0 expr.toCore.atoms known reads
      · contradiction


private def unitBudget (size : Nat) : Nat := indexWidthBudget size + 80 * size + 80

private theorem findDecl_unitBudget (decls : StraightDeclIndex) (name : Name) (size : Nat)
    (nameFit : name.text.utf8ByteSize + 1 ≤ size) :
    (findDeclWithWork name decls).cost ≤ unitBudget size := by
  have cost := findDeclWithWork_bound decls name
  unfold unitBudget
  omega

private theorem isCopy_cost (decls : StraightDeclIndex) (ty : Ty) :
    (ty.isCopyWithWork decls).cost = 1 := by
  cases ty <;> rfl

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

private theorem keyFor_width {x : Var} (packed : KeyFor x) :
    packed.val.encoded.length + 1 = variableWidth x := by
  rw [packed.val.canonical, packed.property, key_length]
  rfl

private theorem lookupPacked_unitBudget (ctx : IndexedContext) (x : Var)
    (packed : KeyFor x) (size : Nat) (fits : variableWidth x ≤ size) :
    (ctx.lookupPackedWithWork packed.val).cost ≤ unitBudget size := by
  have bound := lookupPackedWithWork_bound ctx packed.val
  rw [keyFor_width packed] at bound
  unfold unitBudget
  omega

private theorem prepareKey_budget (vars : PackedVars) (x : Var) (size : Nat) (fits : variableWidth x ≤ size) :
    (vars.resolve x).cost ≤ unitBudget size := by
  have bound := key_index_budget x size fits
  have packed := vars.resolve_bound x
  unfold unitBudget
  omega

private theorem prepareAtomKey_budget (vars : PackedVars) (atom : Atom) (size : Nat) (fits : atomWorkWidth atom ≤ size) :
    (prepareAtomKey vars atom).cost ≤ unitBudget size := by
  cases atom with
  | int | bool => exact Nat.zero_le _
  | copy x | move x => exact prepareKey_budget vars x size fits

private theorem prepareAtomKeys_budget (vars : PackedVars) (atoms : List Atom) (size : Nat)
    (fits : ∀ atom ∈ atoms, atomWorkWidth atom ≤ size) :
    (prepareAtomKeys vars atoms).cost ≤ atoms.length * unitBudget size := by
  induction atoms with
  | nil => simp [prepareAtomKeys, Pure.pure, WorkM.pure]
  | cons atom rest ih =>
    have head := prepareAtomKey_budget vars atom size (fits atom List.mem_cons_self)
    have tail := ih fun item present => fits item (List.mem_cons_of_mem _ present)
    simp only [prepareAtomKeys, WorkM.bind, Pure.pure, WorkM.pure, Nat.add_zero,
      List.length_cons, Nat.add_mul, Nat.one_mul]
    omega

private theorem inferAtomType_budget (ctx : IndexedContext) (atom : Atom) (packed : AtomKey atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) :
    (inferAtomTypeWithWork ctx atom packed).cost ≤ unitBudget size + 1 := by
  cases atom with
  | int ty value =>
    change intWidth value ≤ size at fits
    change 4 * intWidth value + 4 ≤ _
    unfold unitBudget
    omega
  | bool => simp [inferAtomTypeWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | copy x | move x =>
    exact Nat.succ_le_succ (lookupPacked_unitBudget ctx x packed size fits)

private theorem useBinding_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (x : Var) (packed : KeyFor x) (moved : Bool)
    (size : Nat) (keysFit : variableWidth x ≤ size) :
    (useBindingWithWork decls ctx x packed moved).cost ≤ 3 * unitBudget size + 3 := by
  have lookup := lookupPacked_unitBudget ctx x packed size keysFit
  simp only [useBindingWithWork, lookupPackedWithWork_result, packed.property, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  cases found : ctx.lookup x with
  | none => simp only; omega
  | some entry =>
    simp only
    have copy := isCopy_cost decls entry.ty
    have mark : (ctx.markPackedWithWork packed.val moved entry).cost ≤ unitBudget size := by
      have raw := mark_unitBudget ctx x moved entry size keysFit
      rw [markWithWork_cost] at raw
      rw [markPackedWithWork_cost]
      rw [packed.val.canonical, packed.property]
      omega
    split
    · split <;> simp only <;> omega
    · simp only; omega

private theorem useAtom_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (atom : Atom) (packed : AtomKey atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) :
    (useAtomWithWork decls ctx atom packed).cost ≤ 3 * unitBudget size + 3 := by
  cases atom with
  | int | bool => simp [useAtomWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | copy x | move x => exact useBinding_budget decls ctx x packed _ size fits

private theorem knownAtom_budget (ctx : IndexedContext) (atom : Atom) (packed : AtomKey atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) :
    (knownAtomWithWork ctx atom packed).cost ≤ unitBudget size + 1 := by
  cases atom with
  | int | bool | move => simp [knownAtomWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | copy x => exact Nat.succ_le_succ (lookupPacked_unitBudget ctx x packed size fits)

private theorem knownAtom_width (ctx : IndexedContext) (atom : Atom) (packed : AtomKey atom) (size : Nat)
    (fit : atomWorkWidth atom ≤ size) (large : 65 ≤ size) (known : ContextKnown ctx) :
    knownWidth (knownAtomWithWork ctx atom packed).result ≤ size := by
  rw [knownAtomWithWork_result]
  cases atom with
  | int => exact fit
  | bool | move => exact Nat.le_trans (by decide : 1 ≤ 65) large
  | copy x =>
    simp only [knownAtom]
    cases found : ctx.lookup x with
    | none => exact Nat.le_trans (by decide : 1 ≤ 65) large
    | some entry => exact Nat.le_trans (known x entry found) large

private theorem atomBounds_budget (ctx : IndexedContext) (atom : Atom) (packed : AtomKey atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) :
    (atomBoundsWithWork ctx atom packed).cost ≤ unitBudget size + 1 := by
  cases atom with
  | int | bool | move => simp [atomBoundsWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | copy x => exact Nat.succ_le_succ (lookupPacked_unitBudget ctx x packed size fits)

private theorem min_inRange (ty : IntTy) : ty.inRange ty.min = true := by cases ty <;> decide
private theorem max_inRange (ty : IntTy) : ty.inRange ty.max = true := by cases ty <;> decide

private theorem atomBounds_width (ctx : IndexedContext) (atom : Atom) (packed : AtomKey atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) (large : 65 ≤ size) (known : ContextKnown ctx)
    {ty : IntTy} {lo hi : Int}
    (bounds : (atomBoundsWithWork ctx atom packed).result = some (ty, lo, hi)) :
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
      have bounded := Nat.le_trans (known x entry found) large
      simp only [found] at bounds
      split at bounds
      · rename_i t _ value _ knownEq
        cases bounds
        rw [knownEq] at bounded
        exact ⟨bounded, bounded⟩
      · rename_i t _ _ _ _
        cases bounds
        exact ⟨Nat.le_trans (intRangeWidth _ _ (min_inRange _)) large,
          Nat.le_trans (intRangeWidth _ _ (max_inRange _)) large⟩
      · contradiction


private theorem passWork_budget {ε α β : Type} (ran : WorkM (Except ε α))
    (next : α → WorkM (Except ε β)) (headBudget tailBudget : Nat)
    (head : ran.cost ≤ headBudget)
    (tail : ∀ value, ran.result = .ok value → (next value).cost ≤ tailBudget) :
    (passWork ran next).cost ≤ headBudget + tailBudget := by
  simp only [passWork, WorkM.bind]
  split
  · simpa [Pure.pure, WorkM.pure] using Nat.le_trans head (Nat.le_add_right headBudget tailBudget)
  · rename_i value success
    exact Nat.add_le_add head (tail value success)

private theorem readAtoms_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (slot : Nat)
    (atoms : List Atom) (keys : AtomKeys atoms) (size : Nat) (fits : ∀ atom ∈ atoms, atomWorkWidth atom ≤ size) :
    (readAtomsWithWork decls ctx slot atoms keys).cost ≤ atoms.length * (3 * unitBudget size + 4) := by
  induction atoms generalizing ctx slot with
  | nil => simp [readAtomsWithWork, Pure.pure, WorkM.pure]
  | cons atom rest ih =>
    have head := useAtom_budget decls ctx atom keys.1 size (fits atom List.mem_cons_self)
    simp only [readAtomsWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure,
      List.length_cons, Nat.add_mul, Nat.one_mul]
    split
    · simp only
      omega
    · rename_i next _
      have tail := ih next (slot + 1) keys.2
        (fun item included => fits item (List.mem_cons_of_mem _ included))
      omega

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

private theorem readStraightAtoms_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (expr : StraightExpr) (keys : ExprKeys expr)
    (size : Nat) (fits : straightExpressionSize expr ≤ size) :
    (readAtomsWithWork decls ctx 0 (straightAtoms expr) keys).cost ≤ 6 * unitBudget size + 8 := by
  have work := readAtoms_budget decls ctx 0 (straightAtoms expr) keys size
    (straightAtoms_fit expr size fits)
  have count := Nat.mul_le_mul_right (3 * unitBudget size + 4) (straightAtoms_count expr)
  exact Nat.le_trans work (Nat.le_trans count (by omega))


private theorem inferAddOperand_budget (ctx : IndexedContext) (atom : Atom) (packed : AtomKey atom) (size : Nat)
    (fits : atomWorkWidth atom ≤ size) :
    (inferAddOperandWithWork ctx atom packed).cost ≤ unitBudget size + 2 := by
  exact Nat.succ_le_succ (inferAtomType_budget ctx atom packed size fits)

private theorem inferStraightExpr_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (expr : StraightExpr) (keys : ExprKeys expr)
    (size : Nat) (fits : straightExpressionSize expr ≤ size) :
    (inferStraightExprWithWork decls ctx expr keys).cost ≤ 2 * unitBudget size + 5 := by
  have atomFits := straightAtoms_fit expr size fits
  cases expr with
  | scalar written =>
    cases written with
    | atom atom =>
      have budget := inferAtomType_budget ctx atom.toCore keys.1 size (atomFits _ List.mem_cons_self)
      change (inferAtomTypeWithWork ctx atom.toCore keys.1).cost ≤ _
      omega
    | add left right =>
      have first := inferAddOperand_budget ctx left.toCore keys.1 size (atomFits _ List.mem_cons_self)
      have second := inferAddOperand_budget ctx right.toCore keys.2.1 size
        (atomFits _ (List.mem_cons_of_mem _ List.mem_cons_self))
      simp only [inferStraightExprWithWork, inferStraightAddWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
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
    have budget := inferAtomType_budget ctx (.move x) keys.1 size (atomFits _ List.mem_cons_self)
    change (inferAtomTypeWithWork ctx (.move x) keys.1).cost ≤ _
    omega
  | construct name =>
    change 1 + name.text.utf8ByteSize ≤ size at fits
    have budget := findDecl_unitBudget decls name size (by omega)
    change (findDeclWithWork name decls).cost + 2 ≤ _
    omega

private theorem tyComparison_budget (left right : Ty) (size : Nat)
    (rightFit : typeWidth right ≤ size) : tyComparisonWork left right ≤ unitBudget size := by
  cases left <;> cases right <;> simp [tyComparisonWork, unitBudget]
  rename_i a b
  have width := Nat.min_le_right a.text.utf8ByteSize b.text.utf8ByteSize
  simp only [typeWidth] at rightFit
  unfold nominalComparisonWork
  omega

private theorem requireStraightType_budget (decls : StraightDeclIndex) (ctx : IndexedContext) (expected : Ty)
    (expr : StraightExpr) (keys : ExprKeys expr) (size : Nat) (fits : straightExpressionSize expr ≤ size)
    (expectedFit : typeWidth expected ≤ size) :
    (requireStraightTypeWithWork decls ctx expected expr keys).cost ≤ 3 * unitBudget size + 5 := by
  unfold requireStraightTypeWithWork
  have head := inferStraightExpr_budget decls ctx expr keys size fits
  apply Nat.le_trans (m := (2 * unitBudget size + 5) + unitBudget size)
  · exact passWork_budget _ _ _ _ head fun actual _ => tyComparison_budget actual expected size expectedFit
  · omega

private theorem permitsAddition_budget (ctx : IndexedContext) (left right : Atom) (leftKey : AtomKey left) (rightKey : AtomKey right) (size : Nat)
    (leftFit : atomWorkWidth left ≤ size) (rightFit : atomWorkWidth right ≤ size)
    (large : 65 ≤ size) (known : ContextKnown ctx) :
    (permitsAdditionWithWork ctx left right leftKey rightKey).cost ≤ 3 * unitBudget size := by
  have leftCost := atomBounds_budget ctx left leftKey size leftFit
  have rightCost := atomBounds_budget ctx right rightKey size rightFit
  simp only [permitsAdditionWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  split
  · rename_i ty a b other c d leftEq rightEq
    have leftWidth := atomBounds_width ctx left leftKey size leftFit large known leftEq
    have rightWidth := atomBounds_width ctx right rightKey size rightFit large known rightEq
    rcases leftWidth with ⟨aWidth, bWidth⟩
    rcases rightWidth with ⟨cWidth, dWidth⟩
    unfold intWidth at aWidth bWidth cWidth dWidth
    simp only
    unfold unitBudget at *
    omega
  · simp only
    unfold unitBudget at *
    omega

private theorem knownAdd_budget (ctx : IndexedContext) (left right : Atom) (leftKey : AtomKey left) (rightKey : AtomKey right) (size : Nat)
    (leftFit : atomWorkWidth left ≤ size) (rightFit : atomWorkWidth right ≤ size)
    (large : 65 ≤ size) (known : ContextKnown ctx) :
    (knownAddWithWork ctx left right leftKey rightKey).cost ≤ 3 * unitBudget size := by
  have leftCost := knownAtom_budget ctx left leftKey size leftFit
  have rightCost := knownAtom_budget ctx right rightKey size rightFit
  have leftWidth := knownAtom_width ctx left leftKey size leftFit large known
  have rightWidth := knownAtom_width ctx right rightKey size rightFit large known
  simp only [knownAddWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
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
    (expr : StraightExpr) (keys : ExprKeys expr) (size : Nat) (fits : straightExpressionSize expr ≤ size)
    (large : 65 ≤ size) (known : ContextKnown ctx) :
    (permitsStraightWithWork policy ctx expr keys).cost ≤ 3 * unitBudget size := by
  have atomFits := straightAtoms_fit expr size fits
  cases expr with
  | move | construct => simp [permitsStraightWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] <;> omega
  | scalar scalar =>
    cases scalar with
    | atom => simp [permitsStraightWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] <;> omega
    | add left right =>
      cases policy with
      | runtime => simp [permitsStraightWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] <;> omega
      | static =>
        exact permitsAddition_budget ctx left.toCore right.toCore keys.1 keys.2.1 size
          (atomFits _ List.mem_cons_self) (atomFits _ (List.mem_cons_of_mem _ List.mem_cons_self))
          large known

private theorem knownStraight_budget (ctx : IndexedContext) (expr : StraightExpr) (keys : ExprKeys expr)
    (size : Nat) (fits : straightExpressionSize expr ≤ size)
    (large : 65 ≤ size) (known : ContextKnown ctx) :
    (knownStraightExprWithWork ctx expr keys).cost ≤ 3 * unitBudget size := by
  have atomFits := straightAtoms_fit expr size fits
  cases expr with
  | move | construct => simp [knownStraightExprWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] <;> omega
  | scalar scalar =>
    cases scalar with
    | atom atom =>
      have work := knownAtom_budget ctx atom.toCore keys.1 size (atomFits _ List.mem_cons_self)
      change (knownAtomWithWork ctx atom.toCore keys.1).cost ≤ _
      unfold unitBudget at *
      omega
    | add left right =>
      exact knownAdd_budget ctx left.toCore right.toCore keys.1 keys.2.1 size
        (atomFits _ List.mem_cons_self) (atomFits _ (List.mem_cons_of_mem _ List.mem_cons_self))
        large known

private theorem knownStraightFields_budget (ctx : IndexedContext) (expr : StraightExpr) (keys : ExprKeys expr)
    (size : Nat) (fits : straightExpressionSize expr ≤ size) :
    (knownStraightFieldsWithWork ctx expr keys).cost ≤ unitBudget size + 1 := by
  have atomFits := straightAtoms_fit expr size fits
  cases expr with
  | scalar scalar =>
    cases scalar with
    | add => simp [knownStraightFieldsWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    | atom atom =>
      cases atom with
      | lit => simp [knownStraightFieldsWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
      | var x => exact Nat.succ_le_succ (lookupPacked_unitBudget ctx x keys.1 size (atomFits _ List.mem_cons_self))
  | move x => exact Nat.succ_le_succ (lookupPacked_unitBudget ctx x keys.1 size (atomFits _ List.mem_cons_self))
  | construct => simp [knownStraightFieldsWithWork, unitBudget, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]

private theorem checkStraightExpr_budget (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) (keys : ExprKeys expr) (size : Nat)
    (fits : straightExpressionSize expr ≤ size) (tyFit : typeWidth ty ≤ size)
    (large : 65 ≤ size) (known : ContextKnown ctx) :
    (checkStraightExprWithWork policy decls ctx ty expr keys).cost ≤ 12 * unitBudget size + 13 := by
  unfold checkStraightExprWithWork
  apply Nat.le_trans (m := (3 * unitBudget size + 5) +
    ((6 * unitBudget size + 8) + 3 * unitBudget size))
  · apply passWork_budget
    · exact requireStraightType_budget decls ctx ty expr keys size fits tyFit
    · intro _ _
      apply passWork_budget (headBudget := 6 * unitBudget size + 8) (tailBudget := 3 * unitBudget size)
      · exact readStraightAtoms_budget decls ctx expr keys size fits
      · intro _ _
        have budget := permitsStraight_budget policy ctx expr keys size fits large known
        exact budget
  · omega


open StageInterface (StraightBinding StraightType)

private theorem straightType_width (ty : StraightType) : typeWidth ty.toCore ≤ ty.workSize := by
  cases ty with
  | u8 => exact Nat.le_refl 1
  | nominal name =>
    change name.text.utf8ByteSize + 1 ≤ 1 + name.text.utf8ByteSize
    omega

private theorem prepareExprKeys_budget (vars : PackedVars) (expr : StraightExpr) (size : Nat)
    (fits : straightExpressionSize expr ≤ size) :
    (prepareAtomKeys vars (straightAtoms expr)).cost ≤ 2 * unitBudget size :=
  Nat.le_trans (prepareAtomKeys_budget vars _ size (straightAtoms_fit expr size fits))
    (Nat.mul_le_mul_right _ (straightAtoms_count expr))

private theorem checkNamedBinding_budget (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (x : Var) (ty : Ty) (expr : StraightExpr) (size : Nat)
    (keyFit : variableWidth x ≤ size) (tyFit : typeWidth ty ≤ size)
    (exprFit : straightExpressionSize expr ≤ size)
    (large : 65 ≤ size) (known : ContextKnown ctx) :
    (checkNamedBindingWithWork vars policy decls ctx x ty expr).cost ≤ 20 * unitBudget size + 16 := by
  have encoded := vars.resolve_bound x
  have encoding := key_index_budget x size keyFit
  have lookup := lookupPackedWithWork_bound ctx (vars.resolve x).result.val
  rw [keyFor_width (vars.resolve x).result] at lookup
  have total : (vars.resolve x).cost + (ctx.lookupPackedWithWork (vars.resolve x).result.val).cost
      ≤ unitBudget size := by unfold unitBudget; omega
  let keys := (prepareAtomKeys vars (straightAtoms expr)).result
  have packed := prepareExprKeys_budget vars expr size exprFit
  have check := checkStraightExpr_budget policy decls ctx ty expr keys size exprFit tyFit large known
  have knownCost := knownStraight_budget ctx expr keys size exprFit large known
  have fields := knownStraightFields_budget ctx expr keys size exprFit
  simp only [checkNamedBindingWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  rw [show (prepareAtomKeys vars (straightAtoms expr)).result = keys from rfl]
  split
  · simp only
    omega
  · simp only [passWork, WorkM.bind]
    split
    · simp only [Pure.pure, WorkM.pure]
      omega
    · rename_i next _
      let entry : Entry :=
        { ty := ty, live := true, used := false, known := (knownStraightExprWithWork ctx expr keys).result,
          kfields := (knownStraightFieldsWithWork ctx expr keys).result }
      have bind : (next.bindPackedWithWork (vars.resolve x).result.val entry).cost ≤ unitBudget size := by
        rw [bindPackedWithWork_cost, keyFor_width (vars.resolve x).result]
        unfold unitBudget
        omega
      simp only
      dsimp only [entry] at bind
      omega

private theorem checkWildBinding_budget (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (ty : Ty) (expr : StraightExpr) (size : Nat)
    (tyFit : typeWidth ty ≤ size) (exprFit : straightExpressionSize expr ≤ size)
    (large : 65 ≤ size) (known : ContextKnown ctx) :
    (checkWildBindingWithWork vars policy decls ctx ty expr).cost ≤ 20 * unitBudget size + 16 := by
  let keys := (prepareAtomKeys vars (straightAtoms expr)).result
  have packed := prepareExprKeys_budget vars expr size exprFit
  have check := checkStraightExpr_budget policy decls ctx ty expr keys size exprFit tyFit large known
  have copy := isCopy_cost decls ty
  simp only [checkWildBindingWithWork, WorkM.bind, passWork]
  rw [show (prepareAtomKeys vars (straightAtoms expr)).result = keys from rfl]
  split <;> simp only [WorkM.charge, Pure.pure, WorkM.pure] <;> omega

private theorem checkDestructure_budget (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (name : Name) (expr : StraightExpr) (size : Nat)
    (nameFit : name.text.utf8ByteSize + 1 ≤ size) (exprFit : straightExpressionSize expr ≤ size)
    (large : 65 ≤ size) (known : ContextKnown ctx) :
    (checkDestructureWithWork vars policy decls ctx name expr).cost ≤ 20 * unitBudget size + 16 := by
  let keys := (prepareAtomKeys vars (straightAtoms expr)).result
  have packed := prepareExprKeys_budget vars expr size exprFit
  have check := checkStraightExpr_budget policy decls ctx (.struct name) expr keys size exprFit nameFit large known
  have lookup := findDecl_unitBudget decls name size nameFit
  simp only [checkDestructureWithWork, WorkM.bind, passWork]
  rw [show (prepareAtomKeys vars (straightAtoms expr)).result = keys from rfl]
  split <;> simp only [WorkM.charge, Pure.pure, WorkM.pure] <;> omega

private theorem checkStraightBinding_budget (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx : IndexedContext) (binding : StraightBinding) (size : Nat)
    (fits : straightBindingSize binding ≤ size)
    (large : 65 ≤ size) (known : ContextKnown ctx) :
    (checkStraightBindingWithWork vars policy decls ctx binding).cost ≤ 20 * unitBudget size + 16 := by
  cases binding with
  | slice0 statement =>
    change 1 + variableWidth statement.x + scalarExpressionSize statement.e ≤ size at fits
    exact checkNamedBinding_budget vars policy decls ctx statement.x (.scalar (.int .u8)) (.scalar statement.e) size
      (by omega) (show 1 ≤ size by omega) (show scalarExpressionSize statement.e ≤ size by omega) large known
  | bind binder ty expr =>
    have width := straightType_width ty
    change 1 + binder.workSize + ty.workSize + straightExpressionSize expr ≤ size at fits
    cases binder with
    | name x =>
      change 1 + variableWidth x + ty.workSize + straightExpressionSize expr ≤ size at fits
      exact checkNamedBinding_budget vars policy decls ctx x ty.toCore expr size
        (by omega) (by omega) (by omega) large known
    | wild =>
      exact checkWildBinding_budget vars policy decls ctx ty.toCore expr size
        (by omega) (by omega) large known
  | destructure name expr =>
    change 1 + name.text.utf8ByteSize + straightExpressionSize expr ≤ size at fits
    exact checkDestructure_budget vars policy decls ctx name expr size
      (by omega) (by omega) large known

private theorem checkNamedBinding_preserves (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (x : Var) (ty : Ty) (expr : StraightExpr)
    (known : ContextKnown ctx)
    (ran : (checkNamedBindingWithWork vars policy decls ctx x ty expr).result = .ok next) :
    ContextKnown next ∧ next.order = x :: ctx.order := by
  let keys := (prepareAtomKeys vars (straightAtoms expr)).result
  simp only [checkNamedBindingWithWork, bindPackedWithWork_result, (vars.resolve x).result.property, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at ran
  split at ran
  · contradiction
  · simp only [passWork_result] at ran
    rw [show (prepareAtomKeys vars (straightAtoms expr)).result = keys from rfl] at ran
    cases checked : (checkStraightExprWithWork policy decls ctx ty expr keys).result with
    | error => simp [checked, Except.bind] at ran
    | ok intermediate =>
      simp only [checked, Except.bind, Except.ok.injEq] at ran
      subst next
      have ⟨still, order⟩ := checkStraightExpr_preserves policy decls ctx intermediate ty expr keys known checked
      exact ⟨still.bind (knownStraight_width policy decls ctx intermediate ty expr keys known checked),
        (bind_order _ _ _).trans (congrArg (x :: ·) order)⟩

private theorem checkWildBinding_preserves (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (ty : Ty) (expr : StraightExpr) 
    (known : ContextKnown ctx)
    (ran : (checkWildBindingWithWork vars policy decls ctx ty expr).result = .ok next) :
    ContextKnown next ∧ next.order = ctx.order := by
  let keys := (prepareAtomKeys vars (straightAtoms expr)).result
  simp only [checkWildBindingWithWork, passWork_result, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at ran
  rw [show (prepareAtomKeys vars (straightAtoms expr)).result = keys from rfl] at ran
  cases checked : (checkStraightExprWithWork policy decls ctx ty expr keys).result with
  | error => simp [checked, Except.bind] at ran
  | ok intermediate =>
    simp only [checked, Except.bind] at ran
    split at ran <;> try contradiction
    cases ran
    obtain ⟨still, order⟩ := checkStraightExpr_preserves policy decls ctx next ty expr keys known checked
    exact ⟨still, order⟩

private theorem checkDestructure_preserves (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (name : Name) (expr : StraightExpr) 
    (known : ContextKnown ctx)
    (ran : (checkDestructureWithWork vars policy decls ctx name expr).result = .ok next) :
    ContextKnown next ∧ next.order = ctx.order := by
  let keys := (prepareAtomKeys vars (straightAtoms expr)).result
  simp only [checkDestructureWithWork, passWork_result, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at ran
  rw [show (prepareAtomKeys vars (straightAtoms expr)).result = keys from rfl] at ran
  cases checked : (checkStraightExprWithWork policy decls ctx (.struct name) expr keys).result with
  | error => simp [checked, Except.bind] at ran
  | ok intermediate =>
    simp only [checked, Except.bind] at ran
    split at ran
    · contradiction
    · split at ran <;> try contradiction
      cases ran
      obtain ⟨still, order⟩ := checkStraightExpr_preserves policy decls ctx next (.struct name) expr keys known checked
      exact ⟨still, order⟩

private theorem checkStraightBinding_preserves (vars : PackedVars) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ctx next : IndexedContext) (binding : StraightBinding) (known : ContextKnown ctx)
    (ran : (checkStraightBindingWithWork vars policy decls ctx binding).result = .ok next) :
    ContextKnown next ∧ snapshotBudget next.order ≤
      snapshotBudget ctx.order + straightBindingSize binding + 2 := by
  cases binding with
  | slice0 statement =>
    obtain ⟨still, order⟩ := checkNamedBinding_preserves vars policy decls ctx next statement.x
      (.scalar (.int .u8)) (.scalar statement.e) known ran
    refine ⟨still, ?_⟩
    simp only [order, snapshotBudget, straightBindingSize, variableWidth]
    omega
  | bind binder ty expr =>
    cases binder with
    | name x =>
      obtain ⟨still, order⟩ := checkNamedBinding_preserves vars policy decls ctx next x ty.toCore expr known ran
      refine ⟨still, ?_⟩
      simp only [order, snapshotBudget, straightBindingSize, Binder.workSize, variableWidth]
      omega
    | wild =>
      obtain ⟨still, order⟩ := checkWildBinding_preserves vars policy decls ctx next ty.toCore expr known ran
      exact ⟨still, order ▸ by omega⟩
  | destructure name expr =>
    obtain ⟨still, order⟩ := checkDestructure_preserves vars policy decls ctx next name expr known ran
    exact ⟨still, order ▸ by omega⟩

open StageInterface (StraightEnd)

private theorem finishRows_budget (decls : StraightDeclIndex) (atReturn : Bool) (ctx : Ctx) (work : WorkM Unit) :
    (finishRowsWithWork decls atReturn ctx work).cost ≤ work.cost + 2 * ctx.length := by
  induction ctx generalizing work with
  | nil => simp [finishRowsWithWork, WorkM.bind, Pure.pure, WorkM.pure]
  | cons row rest ih =>
    obtain ⟨x, entry⟩ := row
    have copy := isCopy_cost decls entry.ty
    have tail := ih (pure ())
    simp only [Pure.pure, WorkM.pure, Nat.zero_add] at tail
    cases atReturn <;> cases used : entry.used <;> cases live : entry.live <;>
      cases copied : (entry.ty.isCopyWithWork decls).result <;>
      simp only [finishRowsWithWork_cons, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure,
        used, live, copied, copy, Bool.and_true, Bool.and_false, Bool.not_true, Bool.not_false, Bool.false_eq_true, ↓reduceIte, List.length_cons] <;> omega

private theorem finishIndexed_budget (decls : StraightDeclIndex) (atReturn : Bool) (ctx : IndexedContext) :
    (finishIndexedWithWork decls atReturn ctx).cost ≤ 2 * snapshotBudget ctx.order := by
  have snapshot := snapshotWithWork_bound ctx
  have count : ctx.snapshot.length ≤ ctx.order.length := by
    rw [snapshot_eq]
    apply List.length_filterMap_le
  have visits (rows : List Var) : 2 * rows.length ≤ snapshotBudget rows := by
    induction rows with
    | nil => exact Nat.le_refl 0
    | cons x rest ih => simp only [List.length_cons, snapshotBudget]; omega
  have slots := visits ctx.order
  have finish := finishRows_budget decls atReturn ctx.snapshot (pure ())
  change ctx.snapshotWithWork.cost + (finishRowsWithWork decls atReturn ctx.snapshot (pure ())).cost ≤ _
  change (finishRowsWithWork decls atReturn ctx.snapshot (pure ())).cost ≤ 0 + 2 * ctx.snapshot.length at finish
  omega

private def terminalBudget (size : Nat) : Nat :=
  7 * unitBudget size + 8

private theorem checkStraightEnd_budget (vars : PackedVars) (decls : StraightDeclIndex) (ctx : IndexedContext) (ending : StraightEnd)
    (size : Nat) (known : ContextKnown ctx)
    (large : 65 ≤ size) (fits : straightEndSize ending ≤ size) :
    (checkStraightEndWithWork vars decls ctx ending).cost ≤ 2 * snapshotBudget ctx.order + terminalBudget size := by
  cases ending with
  | abort =>
    have bound := finishIndexed_budget decls false ctx
    change (finishIndexedWithWork decls false ctx).cost ≤ _
    unfold terminalBudget
    omega
  | ret atom span =>
    change 1 + scalarAtomWidth atom ≤ size at fits
    have atomFit : atomWorkWidth atom.toCore ≤ size := by rw [scalarAtom_toCore_width]; omega
    have exprFit : straightExpressionSize (.scalar (.atom atom)) ≤ size := fits
    let key := (prepareAtomKey vars atom.toCore).result
    have packed := prepareAtomKey_budget vars atom.toCore size atomFit
    have typed := requireStraightType_budget decls ctx (.scalar (.int .u8)) (.scalar (.atom atom))
      (key, ()) size exprFit (by exact Nat.le_trans (by decide : 1 ≤ 65) large)
    have used := useAtom_budget decls ctx atom.toCore key size atomFit
    have checked : (passWork
        (requireStraightTypeWithWork decls ctx (.scalar (.int .u8)) (.scalar (.atom atom)) (key, ()))
        (fun _ => passWork (passFault ((.operand 0, ·)) (useAtomWithWork decls ctx atom.toCore key))
          (fun next => finishIndexedWithWork decls true next))).cost ≤
        (3 * unitBudget size + 5) + ((3 * unitBudget size + 3) + 2 * snapshotBudget ctx.order) := by
      apply passWork_budget
      · exact typed
      · intro _ _
        apply passWork_budget (headBudget := 3 * unitBudget size + 3)
          (tailBudget := 2 * snapshotBudget ctx.order)
        · exact used
        · intro next ran
          simp only [passFault, useAtomWithWork_result, WorkM.bind, Pure.pure, WorkM.pure] at ran
          have successful : useAtom decls ctx atom.toCore = .ok next := by
            cases actual : useAtom decls ctx atom.toCore <;> simp [actual, Except.mapError] at ran ⊢
            exact ran
          have order := (useAtom_preserves decls ctx next atom.toCore known successful).2
          rw [← order]
          exact finishIndexed_budget decls true next
    simp only [checkStraightEndWithWork, terminalBudget, WorkM.bind]
    rw [show (prepareAtomKey vars atom.toCore).result = key from rfl]
    omega


-- The global depth allowance is multiplied by each row's own width.
private def rowUnitFactor (size : Nat) : Nat :=
  (64 * (size.log2 + 2) + 160) * 65

private theorem unitBudget_row (size width : Nat) (large : 65 ≤ size)
    (fits : width ≤ size) (positive : 1 ≤ width) :
    unitBudget (max 65 width) ≤ rowUnitFactor size * width := by
  let localSize := max 65 width
  have localFit : localSize ≤ size := Nat.max_le_of_le_of_le large fits
  have localPos : localSize ≠ 0 := by dsimp [localSize]; omega
  have depth : localSize.log2 ≤ size.log2 :=
    (Nat.le_log2 (by omega : size ≠ 0)).2 (Nat.le_trans (Nat.log2_self_le localPos) localFit)
  have widthFit : localSize ≤ 65 * width := by
    dsimp only [localSize]
    exact Nat.max_le_of_le_of_le (by omega) (by omega)
  have split := Nat.mul_le_mul_left (64 * localSize) (Nat.add_le_add_right depth 2)
  have scaled := Nat.mul_le_mul_left (64 * (size.log2 + 2) + 160) widthFit
  have localBound : unitBudget localSize ≤ (64 * (size.log2 + 2) + 160) * localSize := by
    unfold unitBudget indexWidthBudget
    rw [Nat.add_mul, Nat.mul_comm (64 * (size.log2 + 2)), ← Nat.mul_assoc,
      Nat.mul_comm localSize 64]
    have : 1 ≤ localSize := by omega
    omega
  exact Nat.le_trans localBound (by simpa only [rowUnitFactor, Nat.mul_assoc] using scaled)

private def statementFactor (size : Nat) : Nat := 20 * rowUnitFactor size + 24

private theorem emitPending_cost {β : Type} (emit : PendingDischarge → WorkM β)
    (free : ∀ row, (emit row).cost = 0)
    (pending : List PendingDischarge) (emitted : WorkM (List β)) :
    (emitPendingWithWork emit pending emitted).cost = emitted.cost + pending.length := by
  induction pending generalizing emitted with
  | nil => rfl
  | cons item rest ih =>
    simp only [emitPendingWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, ih, List.length_cons, free, Nat.add_zero]
    omega

private theorem checkStraightRows_budget {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (free : ∀ row, (emit row).cost = 0) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α)
    (ctx : IndexedContext) (position : Nat) (pending : List PendingDischarge) (work : WorkM Unit) (size : Nat)
    (large : 65 ≤ size)
    (endingFit : straightEndSize ending ≤ size)
    (fits : ∀ item ∈ rows, straightBindingSize (bindingOf item) ≤ size)
    (known : ContextKnown ctx) :
    (checkStraightRowsWithWork vars emit policy decls ending bindingOf rows ctx position pending work).cost ≤
      work.cost + (rows.map (straightBindingSize ∘ bindingOf)).sum * statementFactor size + 2 * snapshotBudget ctx.order +
        pending.length + terminalBudget size + 1 := by
  induction rows generalizing ctx position pending work with
  | nil =>
    have budget := checkStraightEnd_budget vars decls ctx ending size known large endingFit
    simp only [checkStraightRowsWithWork_nil, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.add_zero, List.map_nil, List.sum_nil, Nat.zero_mul]
    split
    · simp only
      omega
    · simp only [emitPending_cost emit free, Nat.zero_add]
      omega
  | cons row rest ih =>
    have rowFit := fits row List.mem_cons_self
    have restFits : ∀ item ∈ rest, straightBindingSize (bindingOf item) ≤ size :=
      fun item included => fits item (List.mem_cons_of_mem _ included)
    let width := straightBindingSize (bindingOf row)
    have positive : 1 ≤ width := by
      dsimp [width]
      cases bindingOf row <;> simp only [straightBindingSize] <;> omega
    have rowBudget := checkStraightBinding_budget vars policy decls ctx (bindingOf row) (max 65 width)
      (Nat.le_max_right _ _) (Nat.le_max_left _ _) known
    have unit := unitBudget_row size width large rowFit positive
    have charged : (checkStraightBindingWithWork vars policy decls ctx (bindingOf row)).cost + 2 * (width + 2) + 2 ≤
        width * statementFactor size := by
      unfold statementFactor
      have variablePart : width * (20 * rowUnitFactor size) = 20 * (rowUnitFactor size * width) := by
        rw [Nat.mul_comm width, Nat.mul_assoc]
      rw [show width * (20 * rowUnitFactor size + 24) =
        20 * (rowUnitFactor size * width) + 24 * width by
        rw [Nat.mul_add, variablePart, Nat.mul_comm width 24]]
      omega
    dsimp only [width] at charged
    simp only [checkStraightRowsWithWork_cons, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, List.map_cons, List.sum_cons, Function.comp_apply, Nat.add_mul]
    split
    · simp only
      omega
    · rename_i next checked
      have ⟨still, growth⟩ := checkStraightBinding_preserves vars policy decls ctx next
        (bindingOf row) known checked
      cases seen : pendingDischarge ctx position policy (bindingOf row).toCore with
      | none =>
        have tail := ih next (position + 1) pending (pure ()) restFits still
        simp only [Pure.pure, WorkM.pure, Nat.zero_add] at tail
        simp only
        omega
      | some item =>
        have tail := ih next (position + 1) (item :: pending) (pure ()) restFits still
        simp only [List.length_cons, Pure.pure, WorkM.pure, Nat.zero_add] at tail
        simp only
        omega

theorem checkStraightBodyWithWork_budget {β : Type} (vars : PackedVars) (emit : PendingDischarge → WorkM β)
    (free : ∀ row, (emit row).cost = 0) (policy : ArithmeticPolicy) (decls : StraightDeclIndex)
    (ending : StraightEnd) {α : Type} (bindingOf : α → StraightBinding) (rows : List α) (size : Nat)
    (large : 65 ≤ size) (endingFit : straightEndSize ending ≤ size)
    (fits : ∀ item ∈ rows, straightBindingSize (bindingOf item) ≤ size) (total : (rows.map (straightBindingSize ∘ bindingOf)).sum ≤ size) :
    (checkStraightBodyWithWork vars emit policy decls ending bindingOf rows).cost ≤
      size * statementFactor size + terminalBudget size + 1 := by
  have body := checkStraightRows_budget vars emit free policy decls ending bindingOf rows .empty 0 [] (pure ()) size
    large endingFit fits ContextKnown.empty
  simp only [List.length_nil, Nat.add_zero, Nat.zero_add, Pure.pure, WorkM.pure, empty, order, List.map_nil, snapshotBudget, Nat.mul_zero] at body
  have scaled := Nat.mul_le_mul_right (statementFactor size) total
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

private theorem convertDecls_checkWork (rows : List (Name × Surface0.Span)) :
    (checkedDeclIndex (convertDeclarations rows).result).cost ≤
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
  size * statementFactor size + terminalBudget size + 63 * size + 2

theorem AdmissionView.checkPositionsWithWork_bound (view : AdmissionView) (policy : ArithmeticPolicy)
    (vars : PackedVars := .empty) :
    (view.checkPositionsWithWork policy vars).cost ≤ admissionWorkBudget view.workSize := by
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
  change view.locatedWithWork.cost + (checkLocatedWork vars projectPosition p policy).cost ≤ _
  unfold checkLocatedWork admissionWorkBudget
  simp only [WorkM.attach, WorkM.bind, WorkM.charge, convertDeclarations_cost]
  split
  · simp only [Pure.pure, WorkM.pure]
    omega
  · rename_i table checked _ _
    let index : StraightDeclIndex := ⟨(convertDeclarations p.declarations).result, table,
      checkedDeclIndex_represents _ checked, convertedDecls_emptyLinear p.declarations⟩
    have body := checkStraightBodyWithWork_budget vars projectPosition (fun _ => rfl) policy index p.ending
      LocatedStraightBinding.statement p.bindings size (by omega) (by omega) fit (by change (p.bindings.map locatedBindingSize).sum ≤ size; omega)
    change view.locatedWithWork.cost + (8 * p.declarations.length +
      (1 + ((checkedDeclIndex (convertDeclarations p.declarations).result).cost +
      (checkStraightBodyWithWork vars projectPosition policy index p.ending LocatedStraightBinding.statement p.bindings).cost))) ≤ _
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

theorem AdmissionView.bindingSafetyWidths_le (view : AdmissionView) :
    (view.located.bindings.map (fun binding =>
      earlyOperationWorkSize (.expression binding.statement.expression))).sum ≤ view.workSize := by
  have total (bindings : List LocatedStraightBinding) :
      (bindings.map (fun binding =>
        earlyOperationWorkSize (.expression binding.statement.expression))).sum ≤
      (bindings.map locatedBindingSize).sum := by
    induction bindings with
    | nil => exact Nat.le_refl 0
    | cons binding rest ih =>
      exact Nat.add_le_add (straightBinding_safetyWidth binding.statement) ih
  exact Nat.le_trans (total view.located.bindings) (by unfold workSize; omega)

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
    (vars : PackedVars)
    {discharges : List Nat} (ran : (view.checkPositionsWithWork policy vars).result = .ok discharges) :
    discharges.length ≤ view.located.bindings.length := by
  simp only [checkPositionsWithWork, checkViewWork, WorkM.bind, locatedWithWork_result] at ran
  change (checkLocatedWork vars projectPosition view.located policy).result = _ at ran
  simp only [checkLocatedWork, WorkM.attach, WorkM.bind, WorkM.charge] at ran
  split at ran
  · contradiction
  · exact checkStraightBodyWithWork_dischargeCount vars projectPosition policy _ view.located.ending
      LocatedStraightBinding.statement view.located.bindings ran

end ConcreteSpec.StageInterface
