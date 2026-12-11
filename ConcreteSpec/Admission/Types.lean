import ConcreteSpec.Spec.Slice1Ownership

namespace ConcreteSpec.Admission

/-- Why an atom could not provide the type required by its enclosing expression. -/
inductive AtomTypeFailure where
  | unbound (binding : Var)
  | outOfRange (type : IntTy) (value : Int)
  deriving DecidableEq

inductive OperandTypeFailure where
  | atomFailure (cause : AtomTypeFailure)
  | wrongType (actual : Ty)
  deriving DecidableEq

/-- A violated Core rule. The enclosing refusal identifies the statement or terminator. -/
inductive Reason where
  | literalOutOfRange (type : IntTy) (value : Int)
  | expressionType (expected : Ty) (actual : Ty)
  | additionOverflowUnproven
  | unknownBinding (binding : Var)
  | movedBinding (binding : Var)
  | copyOfLinear (binding : Var)
  | moveOfCopy (binding : Var)
  | additionOperandType (operand : Atom) (cause : OperandTypeFailure)
  | additionTypeMismatch (left right : Atom) (leftType rightType : IntTy)
  | structFieldType (structName field : Name) (operand : Atom) (expected : STy) (cause : OperandTypeFailure)
  | unknownStructField (structName field : Name)
  | missingStructField (structName field : Name)
  | unknownStruct (name : Name)
  | discardLinear (type : Ty)
  | duplicatePatternField (structName field : Name)
  | unknownPatternField (structName field : Name)
  | missingPatternField (structName field : Name)
  | repeatedPatternBinder (binding : Var)
  | patternBinderAlreadyBound (binding : Var)
  | duplicateStructInitializer (structName field : Name)
  | duplicateBinding (binding : Var)
  | unusedBinding (binding : Var)
  | liveLinearBinding (binding : Var)
  deriving DecidableEq

/-- The written occurrence of the statement or terminator at a position that a refused obligation
names: the operation (or the `return`/`abort` statement), the binder (a local, the wildcard, or a
destructure's struct name), the operand of one Core read by its slot in read order
(`Expr.atoms`; a `return` reads its operand at slot 0), a constructor's struct name, or a binding's
type annotation. The obligation that fails selects it; nothing searches for it. Core's checker
never selects the annotation: an annotation names an undeclared struct only in a refusal of
Slice 1 preparation, which keeps `Surface1.StructDeclared`. -/
inductive Locus where
  | operation
  | binder
  | operand (slot : Nat)
  | constructorName
  | annotation
  deriving DecidableEq, Repr

/-- A refused obligation of one statement or terminator: the occurrence it names and the rule. -/
abbrev Fault := Locus × Reason

/-- A body position identifies one operation in the straight-line Core payload.
The terminator occupies the position immediately after the last statement. A position refusal
carries the occurrence its failing obligation names. -/
inductive Refusal where
  | duplicateStructName (declaration : Nat) (name : Name)
  | duplicateDeclaredField (declaration : Nat) (structName field : Name)
  | reservedStructName (declaration : Nat) (name : Name)
  | atPosition (position : Nat) (locus : Locus) (reason : Reason)
  deriving DecidableEq

/-- Slice 1 has one dischargeable condition: checked addition cannot overflow.
The position selects the expression in the payload, and the context is the
checker state before either operand is read. -/
structure Discharge where
  position : Nat
  type : IntTy
  left : Atom
  right : Atom
  context : Ctx
  deriving DecidableEq

instance : BEq Discharge where
  beq a b := decide (a = b)

instance : LawfulBEq Discharge where
  eq_of_beq := of_decide_eq_true
  rfl := decide_eq_true rfl

end ConcreteSpec.Admission
