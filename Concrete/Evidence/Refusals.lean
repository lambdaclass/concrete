import Concrete.Evidence.Carriers
import Concrete.Evidence.Codecs
import Concrete.Refusal

/-!
# Canonical trees of typed refusals (R-0743 step 7d.4)

A refusal certificate records the typed refusal (`Concrete.Refusal`) the build reported. Its
vocabulary (lexical, parser, surface and Core causes, path admission refusals, manifest
refusals) is written by the rule of `Concrete.Evidence.Carriers`: structures as nested pairs,
constructors as nested sums, invariant-carrying values (a path refusal's byte location) read back
through their decision procedure. A language-rules version is written by its one instance
(`Concrete.Evidence.Codecs`).
-/

namespace Concrete.Evidence.Refusals

open Wire Canonical
open ConcreteSpec.Core ConcreteSpec.StageInterface

/-! ## Slice 1 Core vocabulary and admission refusals -/

instance : Canonical ConcreteSpec.Var := ofEquiv (β := Nat) (fun n => ⟨n⟩) (·.id) (fun _ => rfl)
instance : Canonical ConcreteSpec.Ty :=
  ofEquiv (β := ConcreteSpec.STy ⊕ ConcreteSpec.Name) (fun | .inl t => .scalar t | .inr s => .struct s)
    (fun | .scalar t => .inl t | .struct s => .inr s) (fun t => by cases t <;> rfl)
instance : Canonical ConcreteSpec.Atom :=
  ofEquiv (β := (ConcreteSpec.IntTy × Int) ⊕ Bool ⊕ ConcreteSpec.Var ⊕ ConcreteSpec.Var)
    (fun | .inl (t, n) => .int t n | .inr (.inl b) => .bool b | .inr (.inr (.inl x)) => .copy x
         | .inr (.inr (.inr x)) => .move x)
    (fun | .int t n => .inl (t, n) | .bool b => .inr (.inl b) | .copy x => .inr (.inr (.inl x))
         | .move x => .inr (.inr (.inr x)))
    (fun a => by cases a <;> rfl)

section Admission

open ConcreteSpec.Admission

instance : Canonical AtomTypeFailure :=
  ofEquiv (β := ConcreteSpec.Var ⊕ (ConcreteSpec.IntTy × Int))
    (fun | .inl x => .unbound x | .inr (t, v) => .outOfRange t v)
    (fun | .unbound x => .inl x | .outOfRange t v => .inr (t, v)) (fun f => by cases f <;> rfl)
instance : Canonical OperandTypeFailure :=
  ofEquiv (β := AtomTypeFailure ⊕ ConcreteSpec.Ty) (fun | .inl c => .atomFailure c | .inr t => .wrongType t)
    (fun | .atomFailure c => .inl c | .wrongType t => .inr t) (fun f => by cases f <;> rfl)

/-- The names of a struct and a field. -/
private abbrev Fields := ConcreteSpec.Name × ConcreteSpec.Name

instance : Canonical Reason :=
  ofEquiv (β := (ConcreteSpec.IntTy × Int) ⊕ (ConcreteSpec.Ty × ConcreteSpec.Ty) ⊕ Unit ⊕
      ConcreteSpec.Var ⊕ ConcreteSpec.Var ⊕ ConcreteSpec.Var ⊕ ConcreteSpec.Var ⊕
      (ConcreteSpec.Atom × OperandTypeFailure) ⊕
      (ConcreteSpec.Atom × ConcreteSpec.Atom × ConcreteSpec.IntTy × ConcreteSpec.IntTy) ⊕
      (Fields × ConcreteSpec.Atom × ConcreteSpec.STy × OperandTypeFailure) ⊕
      Fields ⊕ Fields ⊕ ConcreteSpec.Name ⊕ ConcreteSpec.Ty ⊕ Fields ⊕ Fields ⊕ Fields ⊕
      ConcreteSpec.Var ⊕ ConcreteSpec.Var ⊕ Fields ⊕ ConcreteSpec.Var ⊕ ConcreteSpec.Var ⊕
      ConcreteSpec.Var)
    (fun
      | .inl (t, v) => .literalOutOfRange t v
      | .inr (.inl (e, a)) => .expressionType e a
      | .inr (.inr (.inl ())) => .additionOverflowUnproven
      | .inr (.inr (.inr (.inl x))) => .unknownBinding x
      | .inr (.inr (.inr (.inr (.inl x)))) => .movedBinding x
      | .inr (.inr (.inr (.inr (.inr (.inl x))))) => .copyOfLinear x
      | .inr (.inr (.inr (.inr (.inr (.inr (.inl x)))))) => .moveOfCopy x
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (o, c)))))))) => .additionOperandType o c
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (l, r, lt, rt))))))))) => .additionTypeMismatch l r lt rt
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl ((s, f), o, e, c)))))))))) => .structFieldType s f o e c
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f))))))))))) => .unknownStructField s f
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f)))))))))))) => .missingStructField s f
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl n)))))))))))) => .unknownStruct n
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl t))))))))))))) => .discardLinear t
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f))))))))))))))) => .duplicatePatternField s f
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f)))))))))))))))) => .unknownPatternField s f
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f))))))))))))))))) => .missingPatternField s f
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl x))))))))))))))))) => .repeatedPatternBinder x
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl x)))))))))))))))))) => .patternBinderAlreadyBound x
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f)))))))))))))))))))) => .duplicateStructInitializer s f
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl x)))))))))))))))))))) => .duplicateBinding x
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl x))))))))))))))))))))) => .unusedBinding x
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (x)))))))))))))))))))))) => .liveLinearBinding x)
    (fun
      | .literalOutOfRange t v => .inl (t, v)
      | .expressionType e a => .inr (.inl (e, a))
      | .additionOverflowUnproven => .inr (.inr (.inl ()))
      | .unknownBinding x => .inr (.inr (.inr (.inl x)))
      | .movedBinding x => .inr (.inr (.inr (.inr (.inl x))))
      | .copyOfLinear x => .inr (.inr (.inr (.inr (.inr (.inl x)))))
      | .moveOfCopy x => .inr (.inr (.inr (.inr (.inr (.inr (.inl x))))))
      | .additionOperandType o c => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (o, c))))))))
      | .additionTypeMismatch l r lt rt => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (l, r, lt, rt)))))))))
      | .structFieldType s f o e c => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl ((s, f), o, e, c))))))))))
      | .unknownStructField s f => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f)))))))))))
      | .missingStructField s f => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f))))))))))))
      | .unknownStruct n => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl n))))))))))))
      | .discardLinear t => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl t)))))))))))))
      | .duplicatePatternField s f => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f)))))))))))))))
      | .unknownPatternField s f => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f))))))))))))))))
      | .missingPatternField s f => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f)))))))))))))))))
      | .repeatedPatternBinder x => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl x)))))))))))))))))
      | .patternBinderAlreadyBound x => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl x))))))))))))))))))
      | .duplicateStructInitializer s f => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl (s, f))))))))))))))))))))
      | .duplicateBinding x => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl x))))))))))))))))))))
      | .unusedBinding x => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl x)))))))))))))))))))))
      | .liveLinearBinding x => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (x)))))))))))))))))))))))
    (fun r => by cases r <;> rfl)

instance : Canonical ConcreteSpec.Admission.Locus :=
  ofEquiv (β := Unit ⊕ Unit ⊕ Nat ⊕ Unit ⊕ Unit)
    (fun | .inl () => .operation | .inr (.inl ()) => .binder | .inr (.inr (.inl slot)) => .operand slot
         | .inr (.inr (.inr (.inl ()))) => .constructorName | .inr (.inr (.inr (.inr ()))) => .annotation)
    (fun | .operation => .inl () | .binder => .inr (.inl ()) | .operand slot => .inr (.inr (.inl slot))
         | .constructorName => .inr (.inr (.inr (.inl ()))) | .annotation => .inr (.inr (.inr (.inr ()))))
    (fun l => by cases l <;> rfl)

instance : Canonical ConcreteSpec.Admission.Refusal :=
  ofEquiv (β := (Nat × ConcreteSpec.Name) ⊕ (Nat × ConcreteSpec.Name × ConcreteSpec.Name) ⊕
      (Nat × ConcreteSpec.Name) ⊕ (Nat × ConcreteSpec.Admission.Locus × Reason))
    (fun | .inl (d, n) => .duplicateStructName d n | .inr (.inl (d, s, f)) => .duplicateDeclaredField d s f
         | .inr (.inr (.inl (d, n))) => .reservedStructName d n
         | .inr (.inr (.inr (p, l, r))) => .atPosition p l r)
    (fun | .duplicateStructName d n => .inl (d, n) | .duplicateDeclaredField d s f => .inr (.inl (d, s, f))
         | .reservedStructName d n => .inr (.inr (.inl (d, n)))
         | .atPosition p l r => .inr (.inr (.inr (p, l, r))))
    (fun r => by cases r <;> rfl)

end Admission

/-! ## Lexical, parser, surface and Core causes -/

instance : Canonical ConcreteSpec.Surface0.Span :=
  ofEquiv (β := Nat × Nat × Nat × Nat × ConcreteSpec.Core.FileId) (fun (s, e, l, c, f) => ⟨s, e, l, c, f⟩)
    (fun s => (s.start, s.stop, s.line, s.column, s.fileId)) (fun _ => rfl)
instance : Canonical ConcreteSpec.Surface0.Radix :=
  ofEnum (·.ctorIdx) [.decimal, .binary, .octal, .hexadecimal] (fun r => by cases r <;> rfl)
instance : Canonical DecodeReason :=
  ofEnum (·.ctorIdx) [.truncated, .invalidContinuation, .overlong, .surrogate, .tooLarge,
    .unexpectedContinuation, .nul, .bom] (fun r => by cases r <;> rfl)
instance : Canonical StringError :=
  ofEquiv (β := Unit ⊕ Nat ⊕ Nat)
    (fun | .inl () => .unterminated | .inr (.inl e) => .invalidEscape e | .inr (.inr c) => .rawForbidden c)
    (fun | .unterminated => .inl () | .invalidEscape e => .inr (.inl e) | .rawForbidden c => .inr (.inr c))
    (fun e => by cases e <;> rfl)
instance : Canonical ByteError :=
  ofEquiv (β := Nat ⊕ Nat ⊕ Unit)
    (fun | .inl c => .invalidRaw c | .inr (.inl e) => .invalidEscape e | .inr (.inr ()) => .unterminated)
    (fun | .invalidRaw c => .inl c | .invalidEscape e => .inr (.inl e) | .unterminated => .inr (.inr ()))
    (fun e => by cases e <;> rfl)
instance : Canonical IntegerError :=
  ofEquiv (β := ConcreteSpec.Surface0.Radix ⊕ Unit ⊕ List Nat)
    (fun | .inl r => .missingDigits r | .inr (.inl ()) => .leadingZero | .inr (.inr s) => .invalidSuffix s)
    (fun | .missingDigits r => .inl r | .leadingZero => .inr (.inl ()) | .invalidSuffix s => .inr (.inr s))
    (fun e => by cases e <;> rfl)
instance : Canonical LexIssue :=
  ofEquiv (β := DecodeReason ⊕ IntegerError ⊕ StringError ⊕ ByteError ⊕ Unit ⊕ Unit ⊕ Nat)
    (fun | .inl r => .encoding r | .inr (.inl r) => .integer r | .inr (.inr (.inl r)) => .string r
         | .inr (.inr (.inr (.inl r))) => .byte r | .inr (.inr (.inr (.inr (.inl ())))) => .character
         | .inr (.inr (.inr (.inr (.inr (.inl ()))))) => .comment
         | .inr (.inr (.inr (.inr (.inr (.inr l))))) => .digitLimit l)
    (fun | .encoding r => .inl r | .integer r => .inr (.inl r) | .string r => .inr (.inr (.inl r))
         | .byte r => .inr (.inr (.inr (.inl r))) | .character => .inr (.inr (.inr (.inr (.inl ()))))
         | .comment => .inr (.inr (.inr (.inr (.inr (.inl ())))))
         | .digitLimit l => .inr (.inr (.inr (.inr (.inr (.inr l))))))
    (fun i => by cases i <;> rfl)
instance : Canonical Slice0Rules.ParserTransition :=
  ofEquiv (β := Nat ⊕ Bool ⊕ Nat)
    (fun | .inl r => .advance r | .inr (.inl d) => .reduce d | .inr (.inr s) => .finish s)
    (fun | .advance r => .inl r | .reduce d => .inr (.inl d) | .finish s => .inr (.inr s))
    (fun t => by cases t <;> rfl)
instance : Canonical ParserIssue :=
  ofEquiv (β := Nat ⊕ Slice0Rules.ParserTransition)
    (fun | .inl k => [.unexpectedToken, .unexpectedEnd, .trailingTokens, .outsideProduction, .nonDecimal][k]?.getD .nonDecimal
         | .inr t => .internal t)
    (fun | .unexpectedToken => .inl 0 | .unexpectedEnd => .inl 1 | .trailingTokens => .inl 2
         | .outsideProduction => .inl 3 | .nonDecimal => .inl 4 | .internal t => .inr t)
    (fun i => by cases i <;> rfl)
instance : Canonical Surface0Issue :=
  ofEquiv (β := (Nat × ConcreteSpec.Surface0.Span) ⊕ (Nat × String × ConcreteSpec.Surface0.Span))
    (fun | .inl (k, s) => ([.unexpectedEntry s, .wildcard s, .fallthrough s, .unreachable s, .integerSuffix s][k]?).getD
             (.integerSuffix s)
         | .inr (k, n, s) => ([.unknownLocal n s, .duplicateBinder n s, .reservedBinder n s][k]?).getD
             (.reservedBinder n s))
    (fun | .unexpectedEntry s => .inl (0, s) | .wildcard s => .inl (1, s) | .fallthrough s => .inl (2, s)
         | .unreachable s => .inl (3, s) | .integerSuffix s => .inl (4, s)
         | .unknownLocal n s => .inr (0, n, s) | .duplicateBinder n s => .inr (1, n, s)
         | .reservedBinder n s => .inr (2, n, s))
    (fun i => by cases i <;> rfl)
instance : Canonical CoreContext :=
  ofEnum (·.ctorIdx) [.slice0, .returning, .aborting] (fun c => by cases c <;> rfl)
instance : Canonical RefusalCause :=
  ofEquiv (β := (LexIssue × ConcreteSpec.Surface0.Span) ⊕ (ParserIssue × ConcreteSpec.Surface0.Span) ⊕
      Surface0Issue ⊕ (CoreContext × FileSpan × List (ConcreteSpec.Name × FileSpan) × ConcreteSpec.Admission.Refusal))
    (fun | .inl (i, s) => .lexical i s | .inr (.inl (i, s)) => .parser i s | .inr (.inr (.inl i)) => .surface i
         | .inr (.inr (.inr (c, p, r, a))) => .core c p r a)
    (fun | .lexical i s => .inl (i, s) | .parser i s => .inr (.inl (i, s)) | .surface i => .inr (.inr (.inl i))
         | .core c p r a => .inr (.inr (.inr (c, p, r, a))))
    (fun c => by cases c <;> rfl)

/-! ## Path admission refusals -/

instance : Canonical SourcePath.Reason :=
  ofEnum (·.ctorIdx) [.empty, .absolute, .drive, .traversal, .singleDot, .emptyComponent, .nonAscii,
    .backslash, .control, .space, .leadingDot, .trailingDot, .reserved, .componentCap, .pathCap,
    .disallowed] (fun r => by cases r <;> rfl)

/-- A byte location within a path of `length` bytes: start, stop and offset, read back only if
`start ≤ offset ≤ stop ≤ length`. -/
instance (length : Nat) : Canonical (SourcePath.Location length) :=
  ofEmbedding (β := Nat × Nat × Nat)
    (fun (start, stop, offset) =>
      if h : start ≤ offset ∧ offset ≤ stop ∧ stop ≤ length then some ⟨start, stop, offset, h.1, h.2.1, h.2.2⟩
      else none)
    (fun l => (l.start, l.stop, l.offset))
    (fun l => by simp [l.start_le, l.offset_le, l.stop_le])
instance (length : Nat) : Canonical (SourcePath.Violation length) :=
  ofEquiv (β := SourcePath.Reason × SourcePath.Location length) (fun (r, l) => ⟨r, l⟩)
    (fun v => (v.reason, v.location)) (fun _ => rfl)
instance : Canonical SourcePath.Refusal :=
  ofEquiv (β := Σ raw : SourceText, SourcePath.Violation raw.length) (fun ⟨r, v⟩ => ⟨r, v⟩)
    (fun r => ⟨r.raw, r.violation⟩) (fun _ => rfl)

/-! ## Manifest refusals -/

section Manifest

open ConcreteSpec.Project ConcreteSpec.Project.Manifest

instance : Canonical ByteSpan :=
  ofEquiv (β := Nat × Nat) (fun (s, e) => ⟨s, e⟩) (fun s => (s.start, s.stop)) (fun _ => rfl)
instance : Canonical Manifest.Error :=
  ofEquiv (β := ByteSpan ⊕ ByteSpan ⊕ ByteSpan ⊕ (List String × ByteSpan))
    (fun | .inl s => .malformed s | .inr (.inl s) => .badValue s | .inr (.inr (.inl s)) => .depth s
         | .inr (.inr (.inr (p, s))) => .redefined p s)
    (fun | .malformed s => .inl s | .badValue s => .inr (.inl s) | .depth s => .inr (.inr (.inl s))
         | .redefined p s => .inr (.inr (.inr (p, s))))
    (fun e => by cases e <;> rfl)
instance : Canonical Item :=
  ofEquiv (β := List String ⊕ List String ⊕ List String)
    (fun | .inl p => .table p | .inr (.inl p) => .arrayTable p | .inr (.inr p) => .key p)
    (fun | .table p => .inl p | .arrayTable p => .inr (.inl p) | .key p => .inr (.inr p))
    (fun i => by cases i <;> rfl)
instance : Canonical Value :=
  ofEquiv (β := Int ⊕ String ⊕ Bool ⊕ Nat)
    (fun | .inl n => .integer n | .inr (.inl s) => .string s | .inr (.inr (.inl b)) => .boolean b
         | .inr (.inr (.inr k)) => ([.float, .offsetDateTime, .localDateTime, .localDate, .localTime, .array,
             .inlineTable][k]?).getD .inlineTable)
    (fun | .integer n => .inl n | .string s => .inr (.inl s) | .boolean b => .inr (.inr (.inl b))
         | .float => .inr (.inr (.inr 0)) | .offsetDateTime => .inr (.inr (.inr 1))
         | .localDateTime => .inr (.inr (.inr 2)) | .localDate => .inr (.inr (.inr 3))
         | .localTime => .inr (.inr (.inr 4)) | .array => .inr (.inr (.inr 5))
         | .inlineTable => .inr (.inr (.inr 6)))
    (fun v => by cases v <;> rfl)
instance : Canonical PolicyKey :=
  ofEnum (·.ctorIdx) PolicyKey.all (fun k => by cases k <;> rfl)
instance : Canonical SchemaError :=
  ofEquiv (β := (Item × ByteSpan) ⊕ (Value × ByteSpan) ⊕ (Value × ByteSpan) ⊕
      (PolicyKey × Value × ByteSpan) ⊕ (Value × ByteSpan))
    (fun | .inl (i, s) => .unknown i s | .inr (.inl (v, s)) => .languageRulesVersion v s
         | .inr (.inr (.inl (v, s))) => .ssaWorkTicks v s
         | .inr (.inr (.inr (.inl (k, v, s)))) => .clauseValue k v s
         | .inr (.inr (.inr (.inr (v, s)))) => .maxStackBytes v s)
    (fun | .unknown i s => .inl (i, s) | .languageRulesVersion v s => .inr (.inl (v, s))
         | .ssaWorkTicks v s => .inr (.inr (.inl (v, s)))
         | .clauseValue k v s => .inr (.inr (.inr (.inl (k, v, s))))
         | .maxStackBytes v s => .inr (.inr (.inr (.inr (v, s)))))
    (fun e => by cases e <;> rfl)
instance : Canonical PinRefusal :=
  ofEquiv (β := Unit ⊕ (LanguageRulesVersion × LanguageRulesVersion))
    (fun | .inl () => .missing | .inr (r, s) => .unsupported r s)
    (fun | .missing => .inl () | .unsupported r s => .inr (r, s)) (fun r => by cases r <;> rfl)

end Manifest

instance : Canonical ManifestRefusal :=
  ofEquiv (β := String ⊕ Unit ⊕ ConcreteSpec.Project.Manifest.ByteSpan ⊕ ConcreteSpec.Project.Manifest.Error ⊕
      ConcreteSpec.Project.Manifest.SchemaError ⊕
      (ConcreteSpec.Project.PinRefusal × ConcreteSpec.Project.Manifest.ByteSpan))
    (fun | .inl d => .read d | .inr (.inl ()) => .size | .inr (.inr (.inl s)) => .encoding s
         | .inr (.inr (.inr (.inl e))) => .invalid e | .inr (.inr (.inr (.inr (.inl e)))) => .schema e
         | .inr (.inr (.inr (.inr (.inr (p, s))))) => .languagePin p s)
    (fun | .read d => .inl d | .size => .inr (.inl ()) | .encoding s => .inr (.inr (.inl s))
         | .invalid e => .inr (.inr (.inr (.inl e))) | .schema e => .inr (.inr (.inr (.inr (.inl e))))
         | .languagePin p s => .inr (.inr (.inr (.inr (.inr (p, s))))))
    (fun r => by cases r <;> rfl)

/-! ## The typed refusal -/

instance : Canonical SourceMeasure :=
  ofEquiv (β := Unit ⊕ Unit) (fun | .inl () => .tokens | .inr () => .nesting)
    (fun | .tokens => .inl () | .nesting => .inr ()) (fun m => by cases m <;> rfl)

instance : Canonical StackShortfall :=
  ofEquiv (β := Nat ⊕ Backend.LCB.Target ⊕ Unit)
    (fun | .inl d => .exceeds d | .inr (.inl t) => .noChecker t | .inr (.inr ()) => .notAccepted)
    (fun | .exceeds d => .inl d | .noChecker t => .inr (.inl t) | .notAccepted => .inr (.inr ()))
    (fun s => by cases s <;> rfl)

instance : Canonical Refusal :=
  ofEquiv (β := RefusalCause ⊕ SourcePath.Refusal ⊕ ConcreteSpec.Admission.Refusal ⊕
      (String × String × Nat × Nat) ⊕ (String × Nat × Nat) ⊕ (String × StackShortfall × Nat × ConcreteSpec.Project.Manifest.ByteSpan) ⊕
      (String × String) ⊕ String ⊕ ManifestRefusal ⊕ String ⊕ String ⊕ (SourceMeasure × FileSpan × Nat))
    (fun
      | .inl c => .source c
      | .inr (.inl f) => .path f
      | .inr (.inr (.inl r)) => .missingLocation r
      | .inr (.inr (.inr (.inl (b, r, m, l)))) => .backendResource b r m l
      | .inr (.inr (.inr (.inr (.inl (b, a, l))))) => .ssaWork b a l
      | .inr (.inr (.inr (.inr (.inr (.inl (b, m, l, d)))))) => .stackBudget b m l d
      | .inr (.inr (.inr (.inr (.inr (.inr (.inl (b, r))))))) => .backendProfile b r
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl r))))))) => .toolFailure r
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl r)))))))) => .manifest r
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl m))))))))) => .usageError m
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl m)))))))))) => .internal m
      | .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (m, s, l))))))))))) => .sourceLimit m s l)
    (fun
      | .source c => .inl c
      | .path f => .inr (.inl f)
      | .missingLocation r => .inr (.inr (.inl r))
      | .backendResource b r m l => .inr (.inr (.inr (.inl (b, r, m, l))))
      | .ssaWork b a l => .inr (.inr (.inr (.inr (.inl (b, a, l)))))
      | .stackBudget b m l d => .inr (.inr (.inr (.inr (.inr (.inl (b, m, l, d))))))
      | .backendProfile b r => .inr (.inr (.inr (.inr (.inr (.inr (.inl (b, r)))))))
      | .toolFailure r => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl r)))))))
      | .manifest r => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl r))))))))
      | .usageError m => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl m)))))))))
      | .internal m => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inl m))))))))))
      | .sourceLimit m s l => .inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (.inr (m, s, l))))))))))))
    (fun r => by cases r <;> rfl)

end Concrete.Evidence.Refusals
