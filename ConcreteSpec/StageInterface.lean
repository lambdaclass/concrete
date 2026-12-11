import ConcreteSpec.Spec.Slice0Layout
import ConcreteSpec.Spec.Slice0Syntax
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Spec.IndexedChecker
import ConcreteSpec.Spec.NameTrie
import ConcreteSpec.Spec.Work
import ConcreteSpec.Admission.Statics
import ConcreteSpec.Spec.Rules
import ConcreteSpec.Spec.Hybrid
import ConcreteSpec.Spec.Own
import ConcreteSpec.Spec.Observation
import ConcreteSpec.Spec.Surface0

/-! Spec-owned data and signatures at the compiler boundary. -/
namespace ConcreteSpec.StageInterface

open Core Core.SourcePathSpan

abbrev Slice := Core.SliceId

def Slice.val (slice : Slice) : Nat := slice.n.val

def slice0 : Slice := ⟨⟨0, by decide⟩⟩

abbrev FileId := Core.FileId

/-- Coordinates use Core.Span's half-open byte range and 1-based line and column. -/
structure FileSpan where
  file : FileId
  startOffset : Nat
  endOffset : Nat
  line : Nat
  col : Nat
  deriving DecidableEq, Repr

def FileSpan.Binds (span : FileSpan) (project : Project) (specSpan : Span) : Prop :=
  ∃ file, project.files[span.file.index]? = some file ∧
    span.file = specSpan.fileId ∧ specSpan.LocationOk file.source ∧
    span.startOffset = specSpan.startOffset ∧ span.endOffset = specSpan.endOffset ∧
    span.line = specSpan.line ∧ span.col = specSpan.col

structure Source where
  project : Project
  entryFile : FileId
  slice : Slice

structure Located (A : Type) where
  span : FileSpan
  value : A

abbrev Terminal := ConcreteSpec.Surface0.Terminal

def Terminal.HasPayload : Terminal → Bool
  | .ident | .integer | .stringLiteral | .byteLiteral | .label => true
  | _ => false

/-- The decoded values used by grammar actions. -/
inductive TokenValue where
  | fixed (kind : Terminal) (plain : Terminal.HasPayload kind = false)
  | name (text : String)
  | integer (value : Nat) (radix : ConcreteSpec.Surface0.Radix) (suffix : Option IntTy)
  | stringLiteral (bytes : List UInt8)
  | byteLiteral (byte : UInt8)
  | label (name : Name)
  deriving DecidableEq, Repr

def TokenValue.kind : TokenValue → Terminal
  | .fixed kind _ => kind
  | .name _ => .ident
  | .integer .. => .integer
  | .stringLiteral _ => .stringLiteral
  | .byteLiteral _ => .byteLiteral
  | .label _ => .label

inductive SurfaceNode where
  | program | declList | structDecl | body | binding
  | letHead | letAnnotated | letDestructure | return_ | callStmt
  | expr | sumTail | product | productTail | add | group | construct | move_
  | extension (tag : Nat)
  deriving DecidableEq, Repr

inductive SyntaxTree where
  | node (kind : SurfaceNode) (fields : List SyntaxTree)
  | leaf (token : Located TokenValue)

abbrev SurfaceAST (Extra : Slice → Type) (slice : Slice) :=
  SyntaxTree ⊕ Extra slice

abbrev RawPiece := Located ByteArray

structure RetainedToken where
  decoded : Located TokenValue
  spelling : ByteArray

structure TokenStream where
  source : Source
  tokens : Array RetainedToken
  /-- Trivia preceding each token, followed by the EOF trivia. -/
  trivia : Array (Array RawPiece)

/-- Reconstruct from retained pieces only. Each piece must begin at the
current byte offset and cover exactly the bytes it retains. -/
def reconstruct (entry : FileId) (tokens : Array RetainedToken)
    (trivia : Array (Array RawPiece)) : Option ByteArray := do
  if trivia.size != tokens.size + 1 then none else
  let append := fun ((bytes, position) : ByteArray × Position) (piece : RawPiece) =>
    if piece.span.file == entry && piece.span.startOffset == position.byte &&
        piece.span.endOffset == position.byte + piece.value.size && piece.value.size > 0 &&
        piece.span.line == position.line && piece.span.col == position.column then
      some (bytes ++ piece.value, piece.value.data.foldl
        (fun pos byte => pos.advanceByte byte.toNat) position)
    else none
  let state ← (List.range tokens.size).foldlM (fun state index => do
    let before ← trivia[index]?
    let state ← before.foldlM append state
    let token ← tokens[index]?
    append state ⟨token.decoded.span, token.spelling⟩) (ByteArray.empty, {})
  let trailing ← trivia[tokens.size]?
  return (← trailing.foldlM append state).1

structure ParserView where
  source : Source
  tokens : Array (Located TokenValue)

private def sourcePositions (source : SourceText) : Array (Nat × Nat) :=
  ((source.bytes.scanl Position.advanceByte {}).map fun pos => (pos.line, pos.column)).toArray

/-- Compute the zero-width EOF span of `source.entryFile`, including trailing trivia. -/
def eofFileSpan (source : Source) : FileSpan :=
  match source.project.fileAt source.entryFile with
  | none => ⟨source.entryFile, 0, 0, 1, 1⟩
  | some file =>
    let pos := file.source.bytes.foldl Position.advanceByte {}
    ⟨source.entryFile, pos.byte, pos.byte, pos.line, pos.column⟩

/-- Every stream-coordinate refusal projects to its exact registered rule. -/
def locationRefusalRule (reason : LocationRefusal) : RegisteredRule :=
  ⟨reason.ruleId, by cases reason <;> (dsimp [LocationRefusal.ruleId]; decide)⟩

private def validateTokenLocation (files : Array (Array (Nat × Nat))) (span : FileSpan) :
    Option LocationRefusal :=
  match files[span.file.index]? with
  | none => some .unknownFile
  | some table =>
    if !(span.startOffset ≤ span.endOffset) then some .reversedRange
    else if !(span.endOffset < table.size) then some (.pastEnd (table.size - 1))
    else
      match table[span.startOffset]? with
      | none => some (.pastEnd (table.size - 1))
      | some (line, col) =>
        if span.line != line then some (.wrongLine line)
        else if span.col != col then some (.wrongColumn col)
        else none

/-- Validate every token's file, byte range, and starting line/column, returning
either the first offending token's span and exact `LocationRefusal` or the entry
file's EOF from the same coordinate table. Even an empty file has its initial
position in the table. -/
def ParserView.validateCoordinates (input : ParserView) :
    Except (FileSpan × LocationRefusal) FileSpan := do
  let files := (input.source.project.files.map (sourcePositions ∘ File.source)).toArray
  let entry := input.source.entryFile
  let missing : FileSpan := ⟨entry, 0, 0, 1, 1⟩
  let some positions := files[entry.index]? | throw (missing, .unknownFile)
  let some (line, col) := positions.back? | throw (missing, .unknownFile)
  if let some bad := input.tokens.findSome? (fun token =>
      (validateTokenLocation files token.span).map fun reason => (token.span, reason)) then
    throw bad
  let endOffset := positions.size - 1
  return ⟨entry, endOffset, endOffset, line, col⟩

def ParserView.invalidLocation (input : ParserView) : Option (FileSpan × LocationRefusal) :=
  match input.validateCoordinates with
  | .error bad => some bad
  | .ok _ => none

def ParserView.invalidSpan (input : ParserView) : Option FileSpan :=
  input.invalidLocation.map Prod.fst

def ParserView.WF (input : ParserView) : Prop :=
  input.invalidLocation = none

theorem ParserView.invalidSpan_eq_none_iff (input : ParserView) :
    input.invalidSpan = none ↔ input.invalidLocation = none := by
  unfold ParserView.invalidSpan
  cases input.invalidLocation <;> simp

def TokenStream.parserView (stream : TokenStream) : ParserView :=
  ⟨stream.source, (stream.tokens.toList.map RetainedToken.decoded).toArray⟩

/-- AST is the result of the selected typed start action of the shared grammar.
Later slices supply larger action families through the same handoff. -/
structure Parsed (Ast : Type) where
  source : Source
  tree : Ast

structure Origin where
  operation : SiteId
  lexical : FileSpan
  evidenceKey : StableKey
  deriving DecidableEq, Repr

structure ResourceRefusal where
  rule : RuleId
  measured : Nat
  limit : Nat

def sliceOne : Slice := ⟨⟨1, by decide⟩⟩

inductive Surface0Issue where
  | unexpectedEntry (span : Surface0.Span)
  | wildcard (span : Surface0.Span)
  | fallthrough (span : Surface0.Span)
  | unreachable (span : Surface0.Span)
  | integerSuffix (span : Surface0.Span)
  | unknownLocal (name : String) (span : Surface0.Span)
  | duplicateBinder (name : String) (span : Surface0.Span)
  | reservedBinder (name : String) (span : Surface0.Span)
  deriving DecidableEq

def surfaceFileSpan (s : ConcreteSpec.Surface0.Span) : FileSpan :=
  ⟨s.fileId, s.start, s.stop, s.line, s.column⟩

inductive ParserIssue where
  | unexpectedToken | unexpectedEnd | trailingTokens
  | outsideProduction | nonDecimal
  | internal (transition : Slice0Rules.ParserTransition)
  deriving DecidableEq

inductive DecodeReason where
  | truncated | invalidContinuation | overlong | surrogate | tooLarge | unexpectedContinuation | nul | bom
  deriving DecidableEq, Repr

inductive StringError where
  | unterminated | invalidEscape (escaped : Nat) | rawForbidden (c : Nat)
  deriving DecidableEq, Repr

inductive ByteError where
  | invalidRaw (c : Nat) | invalidEscape (escaped : Nat) | unterminated
  deriving DecidableEq, Repr

inductive IntegerError where
  | missingDigits (radix : Surface0.Radix) | leadingZero | invalidSuffix (suffix : List Nat)
  deriving DecidableEq, Repr

inductive LexIssue where
  | encoding (reason : DecodeReason)
  | integer (reason : IntegerError)
  | string (reason : StringError)
  | byte (reason : ByteError)
  | character | comment
  | digitLimit (limit : Nat)
  deriving DecidableEq

/-- Core rules for ownership and arithmetic depend on the admitted slice and terminator. -/
inductive CoreContext where
  | slice0 | returning | aborting
  deriving DecidableEq

/-- Cite the precise static obligation rejected by the shared traversal. -/
private def CoreContext.rule (context : CoreContext) : Admission.Refusal → RegisteredRule
  | .atPosition _ _ reason => match reason with
    | .duplicateBinding _ => ⟨⟨``OwnershipRule.FreshBinder, 1⟩, by decide⟩
    | .patternBinderAlreadyBound _ | .repeatedPatternBinder _ => ⟨⟨``OwnershipRule.FreshPattern, 1⟩, by decide⟩
    | .movedBinding _ | .copyOfLinear _ | .moveOfCopy _ => ⟨⟨``OwnershipRule.ReadAllowed, 1⟩, by decide⟩
    | .liveLinearBinding _ => ⟨⟨``OwnershipRule.ReturnDischarged, 1⟩, by decide⟩
    | .unusedBinding _ => match context with
      | .slice0 => ⟨⟨``Slice0Rules.LocalsUsed, 1⟩, by decide⟩
      | .returning => ⟨⟨``OwnershipRule.ReturnDischarged, 1⟩, by decide⟩
      | .aborting => ⟨⟨``AbortReady, 1⟩, by decide⟩
    | .discardLinear _ => ⟨⟨``WildcardPermitted, 1⟩, by decide⟩
    | .unknownStruct _ => ⟨Surface1.structDeclaredRule, by decide⟩
    | .literalOutOfRange .. | .additionOperandType _ (.atomFailure (.outOfRange ..)) => match context with
      | .slice0 => ⟨⟨``Slice0Rules.LiteralTyped, 1⟩, by decide⟩
      | .returning | .aborting => ⟨⟨``ProgramPermitted, 1⟩, by decide⟩
    | .additionOverflowUnproven => match context with
      | .slice0 => ⟨⟨``Slice0Rules.AdditionFits, 1⟩, by decide⟩
      | .returning | .aborting => ⟨⟨``ProgramPermitted, 1⟩, by decide⟩
    | _ => ⟨⟨``ProgramPermitted, 1⟩, by decide⟩
  | _ => ⟨⟨``ProgramPermitted, 1⟩, by decide⟩

/-- The producer fixes the violation and its location. Later stages transport this
value verbatim. Only Core needs additional locations for related declarations. -/
inductive RefusalCause where
  | lexical (issue : LexIssue) (span : Surface0.Span)
  | parser (issue : ParserIssue) (span : Surface0.Span)
  | surface (issue : Surface0Issue)
  | core (context : CoreContext) (primary : FileSpan) (related : List (Name × FileSpan))
      (reason : Admission.Refusal)
  deriving DecidableEq

private def Surface0Issue.location (reason : Surface0Issue) : RegisteredRule × Surface0.Span :=
  match reason with
  | .unexpectedEntry s => (⟨⟨``Slice0Rules.EntryName, 1⟩, by decide⟩, s)
  | .wildcard s => (⟨⟨``Slice0Rules.NamedBinding, 1⟩, by decide⟩, s)
  | .fallthrough s => (⟨⟨``Slice0Rules.Returns, 1⟩, by decide⟩, s)
  | .unreachable s => (⟨⟨``Slice0Rules.ReachableBody, 1⟩, by decide⟩, s)
  | .integerSuffix s => (⟨⟨``Slice0Rules.ExpectedTypeLiteral, 1⟩, by decide⟩, s)
  | .unknownLocal _ s => (⟨⟨``Slice0Rules.LocalBound, 1⟩, by decide⟩, s)
  | .duplicateBinder _ s => (⟨⟨``Slice0Rules.FreshLocal, 1⟩, by decide⟩, s)
  | .reservedBinder _ s => (⟨⟨``Slice0Rules.UnreservedLocal, 2⟩, by decide⟩, s)

def RefusalCause.citation : RefusalCause → RegisteredRule
  | .lexical (.digitLimit _) _ => ⟨⟨``Slice0Rules.WithinLimit, 1⟩, by decide⟩
  | .lexical _ _ => ⟨⟨``Slice0Rules.Lexed, 2⟩, by decide⟩
  | .parser (.internal _) _ => ⟨⟨``Slice0Rules.ParserCanStep, 1⟩, by decide⟩
  | .parser .outsideProduction _ => ⟨⟨``Slice0Rules.AdmittedProduction, 3⟩, by decide⟩
  | .parser .nonDecimal _ => ⟨⟨``Slice0Rules.DecimalLiteral, 1⟩, by decide⟩
  | .parser _ _ => ⟨⟨``Slice0Rules.Parsed, 1⟩, by decide⟩
  | .surface issue => issue.location.1
  | .core context _ _ reason => context.rule reason

def RefusalCause.rule (cause : RefusalCause) := cause.citation.val

def RefusalCause.primary : RefusalCause → FileSpan
  | .lexical _ span | .parser _ span => surfaceFileSpan span
  | .surface issue => surfaceFileSpan issue.location.2
  | .core _ span .. => span

def RefusalCause.related : RefusalCause → List (Name × FileSpan)
  | .core _ _ related _ => related
  | _ => []

def FileSpan.surface (span : FileSpan) : Surface0.Span :=
  ⟨span.startOffset, span.endOffset, span.line, span.col, span.file⟩

inductive MalformedCause where
  | unexpectedToken
  | unexpectedEnd
  | trailingTokens
  deriving DecidableEq, Repr

inductive UnsupportedCause where
  | production (id : GrammarData.ProductionId)
  | nonDecimal (radix : Surface0.Radix)
  deriving DecidableEq, Repr

inductive ParseRefusal where
  | invalidStream (atSpan : FileSpan) (reason : LocationRefusal)
  | malformed (rule : RegisteredRule) (cause : MalformedCause) (atSpan : FileSpan)
  | unsupported (rule : RegisteredRule) (cause : UnsupportedCause) (atSpan : FileSpan) (required : Slice)
  deriving DecidableEq

def ParseRefusal.registeredRule : ParseRefusal → RegisteredRule
  | .invalidStream _ reason => locationRefusalRule reason
  | .malformed rule _ _ => rule
  | .unsupported rule _ _ _ => rule

def ParseRefusal.ruleId (r : ParseRefusal) : RuleId :=
  r.registeredRule.val

def ParseRefusal.span : ParseRefusal → FileSpan
  | .invalidStream span _ => span
  | .malformed _ _ span => span
  | .unsupported _ _ span _ => span

def ParseRefusal.toParserIssue? : ParseRefusal → Option ParserIssue
  | .invalidStream .. => none
  | .malformed _ .unexpectedToken _ => some .unexpectedToken
  | .malformed _ .unexpectedEnd _ => some .unexpectedEnd
  | .malformed _ .trailingTokens _ => some .trailingTokens
  | .unsupported _ (.production _) _ _ => some .outsideProduction
  | .unsupported _ (.nonDecimal _) _ _ => some .nonDecimal

/-- Canonical identity of an ordered operand, shared with typed MIR reads.
Literal bytes are the integrated Core instance's canonical value encoding. -/
inductive OperandRead where
  | literal (encoding : List UInt8)
  | copy (place : PlaceId) (fields : List FieldId)
  | move (place : PlaceId) (fields : List FieldId)
  | address (place : PlaceId) (fields : List FieldId)
  deriving DecidableEq

/-- The active syntax at an operation's evaluation point. Deferred calls and loop
tests are inspected when evaluated, rather than when their frames are installed. -/
inductive CoreOperation (O : Exec.Operands) where
  | expression (expr : O.Expr)
  | call (callee : FnId) (args : List O.Expr)
  | primitive (primitive : O.Prim) (args : List O.Expr)
  | abort

/-- The semantic operation survives instruction selection. Calls carry their actual callee. -/
inductive Operator where
  | read
  | arithmetic (op : MachineOp)
  | named (operation : Name)
  deriving DecidableEq

inductive Opcode where
  | operator (operation : Operator)
  | call (callee : FnId)
  deriving DecidableEq

structure SafetyCondition (Ty : Type) where
  discriminator : Nat
  trap : TrapKind
  operands : List (Ty × OperandRead)

/-- Every integrated instance shares the scalar representation. Aggregates,
references, and other values occupy the instance-specific arm. -/
inductive CoreValue (Other : Type) where
  | scalar (value : CVal)
  | other (value : Other)

mutual
/-- The declared byte representation, including the offset and representation
of each immediate field. Projections and allocation consume this same tree. -/
structure Layout where
  size : Nat
  align : Nat
  fields : LayoutFields
  deriving DecidableEq, Repr

inductive LayoutFields where
  | nil
  | cons (name : FieldId) (offset : Nat) (child : Layout) (rest : LayoutFields)
  deriving DecidableEq, Repr
end

def Layout.scalar (size align : Nat) : Layout := ⟨size, align, .nil⟩

def LayoutFields.lookup (name : FieldId) : LayoutFields → Option (Nat × Layout)
  | .nil => none
  | .cons key offset child rest => if key = name then some (offset, child) else rest.lookup name

/-- Sibling fields have distinct names and occupy disjoint byte ranges.
Zero-sized fields occupy no bytes (Q3.8) and may share an offset with any sibling. -/
def LayoutFields.disjointFrom (name : FieldId) (offset size : Nat) : LayoutFields → Bool
  | .nil => true
  | .cons otherName otherOffset otherChild rest =>
    decide (name ≠ otherName ∧
      (size = 0 ∨ otherChild.size = 0 ∨
        offset + size ≤ otherOffset ∨ otherOffset + otherChild.size ≤ offset)) &&
      rest.disjointFrom name offset size

mutual
/-- Slice 0 storage geometry at every node, with the strict physical alignment bound
(`align < target.addressCeiling`), relative alignment and containment at every field edge,
and pairwise distinct, non-overlapping sibling fields (ISS-0125). -/
def Layout.WellFormed (target : Target) : Layout → Bool
  | ⟨size, align, fields⟩ => decide (Slice0Layout.StorageGeometry target size align ∧
      align < target.addressCeiling) && fields.check target size align

def LayoutFields.check (target : Target) (size align : Nat) : LayoutFields → Bool
  | .nil => true
  | .cons name offset child rest =>
    decide (child.align ∣ offset ∧ child.align ∣ align ∧ offset + child.size ≤ size) &&
      rest.disjointFrom name offset child.size &&
      child.WellFormed target && rest.check target size align
end

def Layout.project (root : Layout) : List FieldId → Option (Nat × Layout)
  | [] => some (0, root)
  | field :: path => do
    let (offset, child) ← root.fields.lookup field
    let (inner, leaf) ← child.project path
    return (offset + inner, leaf)

private theorem LayoutFields.lookup_geometry {target size align name offset child} {fs : LayoutFields}
    (checked : fs.check target size align) (found : fs.lookup name = some (offset, child)) :
    (child.align ∣ offset ∧ child.align ∣ align ∧ offset + child.size ≤ size) ∧ child.WellFormed target := by
  cases fs with
  | nil => cases found
  | cons key k sub rest =>
    simp only [check, Bool.and_eq_true, decide_eq_true_eq] at checked
    unfold lookup at found
    split at found
    · cases found
      exact ⟨checked.1.1.1, checked.1.2⟩
    · exact lookup_geometry checked.2 found
termination_by structural fs

private theorem LayoutFields.disjointFrom_lookup {name off size other off' child'} {fs : LayoutFields}
    (disj : fs.disjointFrom name off size = true) (found : fs.lookup other = some (off', child')) :
    name ≠ other ∧
      (size = 0 ∨ child'.size = 0 ∨ off + size ≤ off' ∨ off' + child'.size ≤ off) := by
  cases fs with
  | nil => cases found
  | cons key k sub rest =>
    simp only [disjointFrom, Bool.and_eq_true, decide_eq_true_eq] at disj
    unfold lookup at found
    split at found
    · rename_i heq
      subst heq
      cases found
      exact disj.1
    · exact disjointFrom_lookup disj.2 found
termination_by structural fs

private theorem LayoutFields.lookup_disjoint {target size align name₁ name₂ off₁ off₂ child₁ child₂}
    {fs : LayoutFields} (checked : fs.check target size align = true) (ne : name₁ ≠ name₂)
    (found₁ : fs.lookup name₁ = some (off₁, child₁))
    (found₂ : fs.lookup name₂ = some (off₂, child₂)) :
    child₁.size = 0 ∨ child₂.size = 0 ∨
      off₁ + child₁.size ≤ off₂ ∨ off₂ + child₂.size ≤ off₁ := by
  cases fs with
  | nil => cases found₁
  | cons key k sub rest =>
    simp only [check, Bool.and_eq_true, decide_eq_true_eq] at checked
    unfold lookup at found₁ found₂
    split at found₁
    · rename_i eq₁
      subst eq₁
      cases found₁
      simp only [ne, ↓reduceIte] at found₂
      exact (disjointFrom_lookup checked.1.1.2 found₂).2
    · split at found₂
      · rename_i eq₂
        subst eq₂
        cases found₂
        rcases (disjointFrom_lookup checked.1.1.2 found₁).2 with h | h | h | h
        · exact Or.inr (Or.inl h)
        · exact Or.inl h
        · exact Or.inr (Or.inr (Or.inr h))
        · exact Or.inr (Or.inr (Or.inl h))
      · exact lookup_disjoint checked.2 ne found₁ found₂
termination_by structural fs

/-- Distinct immediate fields of a well-formed layout occupy disjoint byte ranges (ISS-0125). -/
theorem Layout.fields_disjoint {target root name₁ name₂ off₁ off₂ child₁ child₂}
    (wf : Layout.WellFormed target root = true) (ne : name₁ ≠ name₂)
    (found₁ : root.fields.lookup name₁ = some (off₁, child₁))
    (found₂ : root.fields.lookup name₂ = some (off₂, child₂)) :
    child₁.size = 0 ∨ child₂.size = 0 ∨
      off₁ + child₁.size ≤ off₂ ∨ off₂ + child₂.size ≤ off₁ := by
  cases root with
  | mk size align fields =>
    exact LayoutFields.lookup_disjoint (Bool.and_eq_true_iff.mp wf).2 ne found₁ found₂

/-- Alignment and containment compose over arbitrary nesting, including empty
fields at the one-past offset. -/
theorem Layout.project_aligned {target root path offset leaf base}
    (wf : Layout.WellFormed target root) (found : root.project path = some (offset, leaf))
    (aligned : root.align ∣ base) :
    leaf.align ∣ base + offset ∧ offset + leaf.size ≤ root.size := by
  induction path generalizing root base offset with
  | nil =>
    cases found
    simpa using aligned
  | cons name tail ih =>
    simp only [Layout.project, Option.bind_eq_bind, Option.pure_def] at found
    cases field : root.fields.lookup name with
    | none => simp [field] at found
    | some pair =>
      obtain ⟨k, child⟩ := pair
      cases nested : child.project tail with
      | none => simp [field, nested] at found
      | some pair =>
        obtain ⟨n, sub⟩ := pair
        simp [field, nested] at found
        obtain ⟨rfl, rfl⟩ := found
        have checked : root.fields.check target root.size root.align := by
          cases root
          exact (Bool.and_eq_true_iff.mp wf).2
        obtain ⟨⟨off, divides, bounds⟩, childWF⟩ := LayoutFields.lookup_geometry checked field
        have h := ih childWF nested (Nat.dvd_add (Nat.dvd_trans divides aligned) off)
        exact ⟨by simpa [Nat.add_assoc] using h.1, by omega⟩

abbrev Declarations := AList DeclId StructDecl

/-- Resolve a unique declared, non-Copy, empty struct. Both the qualified
identity and the spec declaration must agree. -/
def Declarations.emptyLinear (env : Declarations) (id : DeclId) : Bool :=
  let selected := env.filter (fun entry => entry.1 == id)
  match selected.head? with
  | some (_, decl) => selected.tail.isEmpty && decl.name == id.name && !decl.copy && decl.fields.isEmpty
  | none => false

theorem Declarations.emptyLinear_eq (env : Declarations) (id : DeclId) :
    env.emptyLinear id =
      (match env.filter (fun entry => entry.1 == id) with
       | [(_, decl)] => decl.name == id.name && !decl.copy && decl.fields.isEmpty
       | _ => false) := by
  unfold emptyLinear
  cases env.filter (fun entry => entry.1 == id) with
  | nil => rfl
  | cons entry rest => cases entry; cases rest <;> rfl

abbrev LayoutOf (Ty : Type) := Declarations → Target → Ty → Option Layout

inductive AddressStorage where
  | logical
  | zero
  | bytes
  deriving DecidableEq

/-- An address operand identifies its pointee even in the logical execution.
Physical execution also supplies the live, provenance-bearing byte range. -/
structure OperationAddress (Ty : Type) where
  pointee : Ty
  root : PlaceId
  fields : List FieldId
  range : Option Hybrid.Range
  provenance : Hybrid.Place
  storage : AddressStorage := .bytes

structure OperationStore (Value : Type) where
  bytes : Mem.Memory
  ownership : Own.State
  /-- Escaped logical roots, including zero-byte physical roots and suspended callers. -/
  addressedValues : AList Hybrid.Place Value := []

/-- The operand family is supplied by ConcreteSpec. Control, calls and scoped lifetime use Exec. -/
structure CoreLanguage where
  operands : Exec.Operands
  hybridStore : operands.Store = Hybrid.State
  evalIn : Declarations → AList Var operands.Val → operands.Store → operands.Expr →
    Res (operands.Val × operands.Store) := fun _ => operands.eval
  /-- Exact ordered operand reads and trap conditions of the integrated spec operation. -/
  expressionOperator : operands.Expr → Operator
  primitiveOperator : operands.Prim → Operator
  /-- Arguments are already evaluated reads. A checked computation occurs in its own
  Core statement before the call, with its own site and result local. -/
  argumentRead : operands.Expr → Option (operands.Ty × OperandRead)
  argumentReadNoTrap : ∀ expr, (argumentRead expr).isSome →
    ∀ declarations locals store kind, evalIn declarations locals store expr ≠ .trap kind
  OtherValue : Type
  valueShape : operands.Val = CoreValue OtherValue
  /-- The integrated spec determines layouts, scalar types and aggregate representation.
  Aggregate decoding cannot construct a scalar. -/
  layout : LayoutOf operands.Ty
  scalarType : operands.Ty → Option Hybrid.Ty
  literal : (ty : operands.Ty) → List UInt8 → Option operands.Val
  literalCopy : ∀ ty bytes v, literal ty bytes = some v → operands.isCopy ty = true
  typeDecidableEq : DecidableEq operands.Ty
  fieldType : operands.Ty → FieldId → Option operands.Ty
  activeFields : Declarations → operands.Ty → operands.Val → Option (List FieldId)
  operation : Declarations → Operator → List operands.Ty → operands.Ty → List operands.Val →
    Target → List (OperationAddress operands.Ty) → OperationStore operands.Val →
    operands.Val → List operands.Event → OperationStore operands.Val → Prop
  /-- Operations preserve byte-memory well-formedness, block-identity monotonicity,
  and the live backing geometry of every incoming live block, so resident
  materialized handles across active and suspended frames remain valid after an
  operation step (ISS-0125). -/
  preservesResidentHandles :
    ∀ env op inputs output values target addresses before result effects after,
      operation env op inputs output values target addresses before result effects after →
      before.bytes.WellFormed target →
      after.bytes.WellFormed target ∧
      before.bytes.next ≤ after.bytes.next ∧
      ∀ id block, before.bytes.block id = some block → block.live = true →
        ∃ block', after.bytes.block id = some block' ∧
          block'.live = true ∧ block'.space = block.space ∧
          block'.base = block.base ∧ block'.size = block.size ∧ block'.align = block.align
  /-- Relate logical references to physical values using only the backing ranges of
  related live allocations. Aggregate instances relate their fields recursively. -/
  representsValue : Target → AList Hybrid.Place (Option Hybrid.Range) → operands.Ty →
    operands.Val → operands.Val → Prop := fun _ _ _ logical physical => logical = physical
  /-- Operations preserve the bound on issued ownership identities. -/
  preservesOwnIdsBounded :
    ∀ env op inputs output values target addresses before result effects after,
      operation env op inputs output values target addresses before result effects after →
      Own.OwnIdsBounded before.ownership →
      Own.OwnIdsBounded after.ownership
  checkTrap : Opcode → Nat → List operands.Val → Bool
  field : operands.Val → List FieldId → Option operands.Val
  replaceField : operands.Val → List FieldId → operands.Val → Option operands.Val
  encodeOther : Target → operands.Ty → OtherValue → Option (List (Nat × List Mem.MByte))
  decodeOther : Target → operands.Ty → List Mem.MByte → Option OtherValue
  safety : CoreOperation operands → List (SafetyCondition operands.Ty)
  permit : AList Var Own.Descriptor → AList Var operands.Val → operands.Expr →
    Own.State → Option Own.State
  /-- Recognizes an operation that constructs the unique value of a zero-sized linear nominal
  type under the given declarations. A language without such types keeps the default. -/
  zeroSizedConstructor : Declarations → Operator → List operands.Ty → operands.Ty → Bool :=
    fun _ _ _ _ => false
  /-- A recognized constructor reads nothing and builds a value of a linear type whose every
  layout is empty. It is defined on every store and only there: it takes no values or
  addresses, returns the type's unique empty value (no active fields), emits no effect and
  leaves the operation store unchanged. -/
  zeroSizedConstructorSound :
    ∀ env op inputs output, zeroSizedConstructor env op inputs output = true →
      inputs = [] ∧ operands.isCopy output = false ∧
      (∀ target d, layout env target output = some d → d.size = 0) ∧
      ∃ unit, activeFields env output unit = some [] ∧
        ∀ values target addresses before result effects after,
          operation env op inputs output values target addresses before result effects after ↔
            (values = [] ∧ addresses = [] ∧ result = unit ∧ effects = [] ∧ after = before) := by
    intro _ _ _ _ recognized
    exact absurd recognized Bool.false_ne_true

def CoreLanguage.opcode (language : CoreLanguage) : CoreOperation language.operands → Opcode
  | .expression expr => .operator (language.expressionOperator expr)
  | .primitive primitive _ => .operator (language.primitiveOperator primitive)
  | .call callee _ => .call callee
  | .abort => .operator (.named ⟨"abort"⟩)

/-- A hosted Core terminal is the shared source terminal at a Core site (`Transition.SourceOutcome`):
an in-range exit code, or a trap kind at its site. The process status of a trap is not part of it;
the one projection (`Transition.projectObservation`) supplies it. -/
abbrev HostedResult := Transition.SourceOutcome SiteId

/-- Hosted entry returns a u8. Normal statement completion and non-u8 or out-of-range results
have no hosted terminal. -/
def CoreLanguage.hostedResult (language : CoreLanguage) :
    Exec.Final language.operands.Val → Option HostedResult
  | .normal => none
  | .returned value => do
    let .scalar (.int .u8 n) := language.valueShape ▸ value | none
    if h : 0 ≤ n ∧ n < 256 then
      some (.returned ⟨n.toNat, by omega⟩)
    else none
  | .trapped kind site =>
    some (.trapped kind site)

abbrev CoreLanguage.instrumented (language : CoreLanguage)
    (ownership : AList Var Own.Descriptor) (declarations : Declarations := []) : Exec.Operands :=
  Own.instrumentOperands {language.operands with eval := language.evalIn declarations} (AList.lookup ownership) (language.permit ownership)

/-- The early fragment uses the common scalar vocabulary and nominal identities.
Declaration shape, Copy and fragment eligibility are checked by the spec. -/
inductive EarlyTy where
  | scalar (ty : CTy)
  | nominal (decl : DeclId)
  deriving DecidableEq

abbrev EarlyValue := CoreValue DeclId

inductive EarlyOperand where
  | literal (value : CVal)
  | copy (variableId : Var)
  | move (variableId : Var)

inductive EarlyExpr where
  | read (value : EarlyOperand)
  | add (ty : Core.IntTy) (left right : EarlyOperand)
  | constructEmpty (decl : DeclId)
  | consumeEmpty (decl : DeclId) (rhs : EarlyExpr)


def earlyRead (locals : AList Var EarlyValue) : EarlyOperand → Option EarlyValue
  | .literal value => some (.scalar value)
  | .copy localId => do
    let .scalar value ← AList.lookup locals localId | none
    some (.scalar value)
  | .move localId => AList.lookup locals localId

def earlyEval (env : Declarations) (locals : AList Var EarlyValue) : EarlyExpr → Res EarlyValue
  | .read operand =>
    match earlyRead locals operand with
    | some value => .ok value
    | none => .stuck
  | .add ty left right =>
    match earlyRead locals left, earlyRead locals right with
    | some (.scalar (.int lt l)), some (.scalar (.int rt r)) =>
      if lt = ty ∧ rt = ty then (plain ty .add l r).map (CoreValue.scalar ∘ CVal.int ty)
      else .stuck
    | _, _ => .stuck
  | .constructEmpty id => if env.emptyLinear id then .ok (.other id) else .stuck
  | .consumeEmpty id rhs =>
    match earlyEval env locals rhs with
    | .ok (.other actual) => if actual = id && env.emptyLinear id then .ok (.scalar .unit) else .stuck
    | .trap kind => .trap kind
    | _ => .stuck

def earlyPermitRead (own : Own.State) : EarlyOperand → Option Own.State
  | .literal _ => some own
  | .copy localId => do
    let frame ← own.frames.head?
    let root ← AList.lookup frame.locals localId
    Own.accessOwner own root .shared
  | .move localId => do
    let frame ← own.frames.head?
    Own.move own (← AList.lookup frame.locals localId)

def earlyPermit (own : Own.State) : EarlyExpr → Option Own.State
  | .read read => earlyPermitRead own read
  | .add _ left right => (earlyPermitRead own left).bind (earlyPermitRead · right)
  | .constructEmpty _ => some own
  | .consumeEmpty _ rhs => earlyPermit own rhs

/-- Emit the same little-endian octets as the logical memory encoder. On the
safety path the count is the scalar type's byte size, at most eight. -/
private def earlyLiteralBytes : Nat → Nat → List UInt8
  | 0, _ => []
  | count + 1, value => UInt8.ofNat (value % 256) :: earlyLiteralBytes count (value / 256)

private theorem earlyLiteralBytes_eq (count value : Nat) :
    earlyLiteralBytes count value = (Mem.leBytes count value).map (fun b => UInt8.ofNat b.val) := by
  induction count generalizing value with
  | zero => rfl
  | succ count ih => simp only [earlyLiteralBytes, Mem.leBytes, List.map_cons, ih]

private def earlyIntRead (ty : Core.IntTy) : EarlyOperand → Option (EarlyTy × OperandRead)
  | .literal (.int actual n) =>
    if ty = actual then
      some (.scalar (.int ty), .literal (earlyLiteralBytes ty.byteSize (toBits ty n)))
    else none
  | .copy localId => some (.scalar (.int ty), .copy ⟨localId.id⟩ [])
  | _ => none

private def earlyOperation (env : Declarations) (op : Operator) (types : List EarlyTy)
    (ty : EarlyTy) (values : List EarlyValue) : Res EarlyValue :=
  match op, types, ty, values with
  | .named ⟨"destructureEmpty"⟩, [.nominal id], .scalar .unit, [.other actual] =>
    if actual = id && env.emptyLinear id then .ok (.scalar .unit) else .stuck
  | .named ⟨"constructEmpty"⟩, [], .nominal id, [] =>
    if env.emptyLinear id then .ok (.other id) else .stuck
  | .read, [.nominal src], .nominal dst, [.other value] =>
    if src = dst && value = dst && env.emptyLinear dst then .ok (.other value) else .stuck
  | .read, [.scalar input], .scalar result, [.scalar value] =>
    if input = result ∧ value.ty = result then .ok (.scalar value) else .stuck
  | .arithmetic (.plain .add), [.scalar (.int left), .scalar (.int right)],
      .scalar (.int result), [.scalar (.int lt l), .scalar (.int rt r)] =>
    if left = result ∧ right = result ∧ lt = result ∧ rt = result then
      (plain result .add l r).map (CoreValue.scalar ∘ CVal.int result)
    else .stuck
  | _, _, _, _ => .stuck

def earlyEvaluate (env : Declarations) (locals : AList Var EarlyValue)
    (store : Hybrid.State) (expr : EarlyExpr) : Res (EarlyValue × Hybrid.State) :=
  (earlyEval env locals expr).map fun value => (value, store)

abbrev earlyOperands : Exec.Operands := {
    Val := EarlyValue
    Ty := EarlyTy
    Expr := EarlyExpr
    Prim := Empty
    Event := Empty
    Store := Hybrid.State
    unitVal := .scalar .unit
    unitTy := .scalar .unit
    isCopy := fun | .scalar _ => true | .nominal _ => false
    eval := earlyEvaluate []
    life := fun _ store => some store
    test := fun | .scalar (.bool value) => some value | _ => none
    allows := fun _ _ _ _ => false }

def earlySafety : CoreOperation earlyOperands → List (SafetyCondition earlyOperands.Ty)
  | .expression (.add ty left right) =>
    match earlyIntRead ty left, earlyIntRead ty right with
    | some l, some r => [⟨0, .overflow, [l, r]⟩]
    | _, _ => []
  | .abort => [⟨0, .abort, []⟩]
  | _ => []

/-- Width of the data inspected when constructing an early operand descriptor. -/
def EarlyOperand.safetyWidth : EarlyOperand → Nat
  | .literal (.int _ value) => value.natAbs.log2 + 1
  | .copy x => (x.id + 1).log2 + 1
  | _ => 1

def earlyOperationWorkSize : CoreOperation earlyOperands → Nat
  | .expression (.add _ left right) => left.safetyWidth + right.safetyWidth
  | _ => 0

/-- An integer descriptor writes at most eight bytes. Reserve the work of
its fixed-width remainder using the observed input width. -/
def earlySafetyWithWork (op : CoreOperation earlyOperands) :
    WorkM (List (SafetyCondition earlyOperands.Ty)) :=
  (WorkM.charge (16 * earlyOperationWorkSize op + 64)).bind fun _ => pure (earlySafety op)

/-- Closed scalar and nominal semantics for the implemented early fragments. -/
def sliceLanguage (_slice : Slice) : CoreLanguage where
  operands := earlyOperands
  hybridStore := rfl
  evalIn := earlyEvaluate
  expressionOperator
    | .add .. => .arithmetic (.plain .add)
    | .constructEmpty _ => .named ⟨"constructEmpty"⟩
    | .consumeEmpty .. => .named ⟨"destructureEmpty"⟩
    | .read _ => .read
  primitiveOperator p := nomatch p
  argumentRead := fun _ => none
  argumentReadNoTrap := by simp
  OtherValue := DeclId
  valueShape := rfl
  layout env target ty :=
    let profile := Slice0Layout.linuxX8664Profile.withByteOrder target.byteOrder
    if target = profile.target then
      match match ty with
        | .scalar (.int intTy) => some (.integer intTy)
        | .nominal id => if env.emptyLinear id then some .logical else none
        | _ => none with
      | none => none
      | some shape =>
        match Slice0Layout.query profile shape with
        | none => none
        | some layout => some (.scalar layout.byteSize layout.alignment)
    else none
  scalarType
    | .scalar ty => some ty
    | .nominal _ => none
  literal ty bytes :=
    match ty with
    | .scalar (.int intTy) =>
      if bytes.length = intTy.byteSize then
        some (.scalar (.int intTy (ofBits intTy (Mem.leValue (bytes.map UInt8.toFin)))))
      else none
    | _ => none
  literalCopy := by
    intro ty bytes value h
    cases ty with
    | scalar _ => rfl
    | nominal _ => contradiction
  typeDecidableEq := inferInstance
  fieldType := fun _ _ => none
  activeFields
    | env, .nominal id, .other actual =>
      if id = actual && env.emptyLinear id then some [] else none
    | _, _, _ => none
  operation := fun env op inputs output values _ addresses before result effects after =>
    addresses = [] ∧ earlyOperation env op inputs output values = .ok result ∧
      effects = [] ∧ before = after
  preservesResidentHandles := by
    intro _ _ _ _ _ _ _ before _ _ after hstep wf
    obtain ⟨_, _, _, rfl⟩ := hstep
    exact ⟨wf, Nat.le_refl _, fun _ block found live => ⟨block, found, live, rfl, rfl, rfl, rfl⟩⟩
  preservesOwnIdsBounded := by
    intro _ _ _ _ _ _ _ before _ _ after hstep hbound
    obtain ⟨_, _, _, rfl⟩ := hstep
    exact hbound
  checkTrap
    | .operator (.arithmetic (.plain .add)), 0, [.scalar (.int lt l), .scalar (.int rt r)] =>
      lt == rt && decide (checked lt .add l r = .error .overflow)
    | _, _, _ => false
  field := fun _ _ => none
  replaceField := fun _ _ _ => none
  encodeOther := fun _ _ _ => none
  decodeOther := fun _ _ _ => none
  safety := earlySafety
  permit _ _ expr own := earlyPermit own expr
  zeroSizedConstructor env op inputs output :=
    match op, inputs, output with
    | .named ⟨"constructEmpty"⟩, [], .nominal id => env.emptyLinear id
    | _, _, _ => false
  zeroSizedConstructorSound := by
    intro env op inputs output recognized
    dsimp only at recognized
    split at recognized
    · rename_i id
      refine ⟨rfl, rfl, ?_, .other id, ?_, ?_⟩
      · intro target d found
        dsimp only at found
        split at found
        · split at found
          · cases found
          · rename_i layout queried
            simp only [Option.some.injEq] at queried
            subst queried
            cases found
            rfl
        · cases found
      · simp [recognized]
      · intro values target addresses before result effects after
        constructor
        · rintro ⟨addressed, ran, emitted, same⟩
          match values, ran with
          | [], ran =>
            simp only [earlyOperation, recognized, ↓reduceIte, Res.ok.injEq] at ran
            exact ⟨rfl, addressed, ran.symm, emitted, same.symm⟩
        · rintro ⟨rfl, rfl, rfl, rfl, rfl⟩
          exact ⟨rfl, by simp [earlyOperation, recognized], rfl, rfl⟩
    · cases recognized

/-- Every layout returned by `sliceLanguage` satisfies the recursive storage
geometry contract for the queried target, including logical empty nominals
(size 0, alignment 1). -/
theorem sliceLanguage_layout_wf (s : Slice) (env : Declarations) (target : Target)
    (ty : (sliceLanguage s).operands.Ty) (d : Layout)
    (found : (sliceLanguage s).layout env target ty = some d) :
    d.WellFormed target = true := by
  unfold sliceLanguage at found
  dsimp only at found
  split at found
  · rename_i sameTarget
    cases horder : target.byteOrder <;>
    · rw [horder] at sameTarget found
      rw [sameTarget]
      cases ty with
      | nominal id =>
        cases hemp : env.emptyLinear id
        · simp only [hemp, Bool.false_eq_true, ↓reduceIte] at found
          cases found
        · simp only [hemp, ↓reduceIte] at found
          cases found
          decide
      | scalar st =>
        cases st with
        | int intTy =>
          cases intTy <;> (cases found; decide)
        | bool | unit | char => cases found
  · cases found


structure MachineProgram (language : CoreLanguage) where
  ownership : AList Var Own.Descriptor
  declarations : Declarations
  body : Exec.Program (language.instrumented ownership declarations)
  entry : FnId
  origins : AList SiteId Origin


structure LocatedBinding where
  statement : ConcreteSpec.Slice0.Stmt
  operationSpan : Surface0.Span
  declarationSpan : Surface0.Span
  /-- An atomic RHS is located at operationSpan. An addition also carries each read. -/
  operandSpans : match statement.e with
    | .atom _ => Unit
    | .add .. => Surface0.Span × Surface0.Span
  name : ConstructName := .unnamed none

/-- The Core reads of a Slice 0 binding with the written span of each, in read order. -/
def LocatedBinding.readSpans (b : LocatedBinding) : List (ConcreteSpec.Atom × Surface0.Span) :=
  match b with
  | ⟨⟨_, .atom a⟩, span, _, _, _⟩ => [(a.toCore, span)]
  | ⟨⟨_, .add l r⟩, _, _, (ls, rs), _⟩ => [(l.toCore, ls), (r.toCore, rs)]

structure EarlyProgram where
  bindings : List LocatedBinding
  ret : ConcreteSpec.Slice0.Atom
  returnSpan : Surface0.Span
  resultSpan : Surface0.Span

def EarlyProgram.eraseLocations (p : EarlyProgram) : Slice0.Program :=
  ⟨p.bindings.map (·.statement), p.ret⟩

def earlyOperand : ConcreteSpec.Slice0.Atom → EarlyOperand
  | .lit n => .literal (.int .u8 n)
  | .var id => .copy id

def earlyExpression : ConcreteSpec.Slice0.Expr → EarlyExpr
  | .atom atom => .read (earlyOperand atom)
  | .add left right => .add .u8 (earlyOperand left) (earlyOperand right)

def earlyOrigin (site : SiteId) (span : Surface0.Span) (entry : FnId)
    (key : FunctionRelativeKey) : SiteId × Origin :=
  (site, ⟨site, ⟨span.fileId, span.start, span.stop, span.line, span.column⟩, ⟨.function entry, key⟩⟩)

/-- The standalone Slice 0 program has one internal function identity. -/
def earlyEntry : FnId :=
  ⟨⟨⟨⟨"standalone"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"main"⟩], by decide⟩, ⟨"main"⟩⟩

/-- The Slice 1 surface fragment has u8 and nominal empty linear structs.
The declaration and operation locations are part of the syntax being admitted. -/
inductive StraightType where
  | u8
  | nominal (name : Name)

inductive StraightExpr where
  | scalar (expr : ConcreteSpec.Slice0.Expr)
  | move (x : Var)
  | construct (name : Name)

inductive StraightBinding where
  | slice0 (statement : Slice0.Stmt)
  | bind (binder : ConcreteSpec.Binder) (ty : StraightType) (rhs : StraightExpr)
  | destructure (name : Name) (rhs : StraightExpr)

/-- A body's terminator. A return carries the span of its written result operand. -/
inductive StraightEnd where
  | ret (atom : ConcreteSpec.Slice0.Atom) (result : Surface0.Span)
  | abort

/-- A located binding. `operandSpans` holds the ordered operand slots: the written operand of each
Core read of the operation, in the checker's read order (`StraightBinding.reads`). -/
structure LocatedStraightBinding where
  statement : StraightBinding
  operationSpan : Surface0.Span
  declarationSpan : Surface0.Span
  operandSpans : List Surface0.Span
  name : ConstructName := .unnamed none
  /-- The written struct name of a constructor operation. -/
  constructorSpan : Option Surface0.Span := none

structure StraightProgram where
  declarations : List (Name × Surface0.Span)
  bindings : List LocatedStraightBinding
  ending : StraightEnd
  endSpan : Surface0.Span

inductive AdmissionView where
  | zero (body : EarlyProgram)
  | one (body : StraightProgram)

def AdmissionView.slice : AdmissionView → Slice
  | .zero _ => slice0
  | .one _ => sliceOne

def AdmissionView.located : AdmissionView → StraightProgram
  | .one p => p
  | .zero p => ⟨[], p.bindings.map (fun b =>
      ⟨.slice0 b.statement, b.operationSpan, b.declarationSpan, b.readSpans.map Prod.snd, b.name, none⟩),
      .ret p.ret p.resultSpan, p.returnSpan⟩

def StraightType.toCore : StraightType → Ty
  | .u8 => .scalar (.int .u8)
  | .nominal name => .struct name

def StraightExpr.toCore : StraightExpr → Expr
  | .scalar e => e.toCore
  | .move x => .atom (.move x)
  | .construct name => .mk name []

def StraightBinding.toCore : StraightBinding → Stmt
  | .slice0 s => s.toCore
  | .bind binder ty rhs => .let_ binder ty.toCore rhs.toCore
  | .destructure name rhs => .letStruct name [] rhs.toCore

def StraightProgram.decls (p : StraightProgram) : Declarations :=
  p.declarations.map fun (name, _) => (⟨earlyEntry.module, name⟩, ⟨name, false, []⟩)

def AdmissionView.program : AdmissionView → ConcreteSpec.Program
  | .zero p => Slice0.toCore p.eraseLocations
  | .one p =>
    ⟨List.map Prod.snd p.decls, p.bindings.map (StraightBinding.toCore ∘ LocatedStraightBinding.statement),
      match p.ending with
      | .ret a _ => .ret a.toCore
      | .abort => .abort ⟨p.bindings.length⟩⟩

/-- Convert rows in order, charging for each visit and for restoring the order. -/
private def convertCoreRowsFrom {α β : Type} (convert : α → β) :
    List α → List β → WorkM Unit → WorkM (List β)
  | [], out, spent => WorkM.bind spent fun _ => WorkM.reverse out
  | row :: rest, out, spent =>
    convertCoreRowsFrom convert rest (convert row :: out)
      (WorkM.bind spent fun _ => WorkM.charge 7)

private theorem convertCoreRowsFrom_result {α β : Type} (convert : α → β) (rows : List α)
    (out : List β) (spent : WorkM Unit) :
    (convertCoreRowsFrom convert rows out spent).result = out.reverse ++ rows.map convert := by
  induction rows generalizing out spent with
  | nil => simp [convertCoreRowsFrom, WorkM.bind]
  | cons row rest ih =>
    simp [convertCoreRowsFrom, ih, List.reverse_cons, List.append_assoc]

private theorem convertCoreRowsFrom_cost {α β : Type} (convert : α → β) (rows : List α)
    (out : List β) (spent : WorkM Unit) :
    (convertCoreRowsFrom convert rows out spent).cost = spent.cost + out.length + 8 * rows.length := by
  induction rows generalizing out spent with
  | nil => simp [convertCoreRowsFrom, WorkM.bind]
  | cons row rest ih =>
    simp [convertCoreRowsFrom, WorkM.bind, ih]
    omega

def convertCoreRows {α β : Type} (convert : α → β) (rows : List α) : WorkM (List β) :=
  convertCoreRowsFrom convert rows [] (WorkM.pure ())

theorem convertCoreRows_result {α β : Type} (convert : α → β) (rows : List α) :
    (convertCoreRows convert rows).result = rows.map convert := by
  simp [convertCoreRows, convertCoreRowsFrom_result]

theorem convertCoreRows_cost {α β : Type} (convert : α → β) (rows : List α) :
    (convertCoreRows convert rows).cost = 8 * rows.length := by
  simp [convertCoreRows, convertCoreRowsFrom_cost, WorkM.pure]

def StraightProgram.endingOrigin (p : StraightProgram) : SiteId × Origin :=
  let endKey : KeyConstruct := ⟨(match p.ending with | .ret .. => .return | .abort => .abort), .unnamed none, []⟩
  earlyOrigin ⟨p.bindings.length⟩ p.endSpan earlyEntry (endKey.key [])

def StraightProgram.bindingOrigins (p : StraightProgram) : AList SiteId Origin :=
  KeyConstruct.mapSiblingKeys .binding (fun row => row.1.name)
    (fun (b, position) => earlyOrigin ⟨position⟩ b.operationSpan earlyEntry) [] p.bindings.zipIdx

def AdmissionView.originAt (v : AdmissionView) (position : Nat) : Option Origin :=
  if position = v.located.bindings.length then some v.located.endingOrigin.2 else
    v.located.bindingOrigins[position]?.map Prod.snd

def StraightBinding.destination : StraightBinding → Option Var
  | .slice0 s => some s.x
  | .bind (.name x) .. => some x
  | _ => none

def AdmissionView.bindingAt (v : AdmissionView) (x : Var) : Option Surface0.Span :=
  (v.located.bindings.find? (fun b => b.statement.destination == some x)).map (·.declarationSpan)

def StraightBinding.rhs : StraightBinding → StraightExpr
  | .slice0 s => .scalar s.e
  | .bind _ _ rhs | .destructure _ rhs => rhs

/-- The Core reads of a binding's operation, in the checker's read order. -/
def StraightBinding.reads (b : StraightBinding) : List ConcreteSpec.Atom := b.rhs.toCore.atoms

/-- A binding whose operation constructs a struct. -/
def StraightBinding.constructs (b : StraightBinding) : Bool :=
  match b.rhs with
  | .construct _ => true
  | _ => false

/-- Every Core read of a binding has exactly one written operand slot, and a constructor keeps its
written struct name. -/
def LocatedStraightBinding.SlotsWF (b : LocatedStraightBinding) : Prop :=
  b.operandSpans.length = b.statement.reads.length ∧
    (b.statement.constructs = true → b.constructorSpan.isSome)

/-- The written result operand of a returning ending. -/
def StraightEnd.resultSpan : StraightEnd → Option Surface0.Span
  | .ret _ result => some result
  | .abort => none

/-- The located program's diagnostic spans beyond its operation origins: declaration names,
binders, the result operand, every operand slot and every constructor's struct name. -/
def StraightProgram.diagnosticSpans (p : StraightProgram) : List Surface0.Span :=
  p.declarations.map Prod.snd ++ p.bindings.map (·.declarationSpan) ++ p.ending.resultSpan.toList ++
    p.bindings.flatMap (·.operandSpans) ++ p.bindings.filterMap (·.constructorSpan)

/-- A binding whose operation is a checked addition, the only binding that can trap. -/
def StraightBinding.traps (b : StraightBinding) : Bool :=
  match b.rhs with
  | .scalar (.add ..) => true
  | _ => false

/-- The trap sites of bindings numbered from `position`: each addition at its position and its
operation location, in order. -/
def StraightProgram.bindingSites : Nat → List LocatedStraightBinding → List (Nat × Surface0.Span)
  | _, [] => []
  | position, b :: rest =>
    (if b.statement.traps then [(position, b.operationSpan)] else []) ++
      bindingSites (position + 1) rest

/-- The trap sites of a prepared program: every addition at its position, then an abort at the
ending's position and location. -/
def StraightProgram.trapSites (p : StraightProgram) : List (Nat × Surface0.Span) :=
  bindingSites 0 p.bindings ++
    match p.ending with
    | .abort => [(p.bindings.length, p.endSpan)]
    | .ret .. => []

def StraightExpr.integrated : StraightExpr → EarlyExpr
  | .scalar e => earlyExpression e
  | .move x => .read (.move x)
  | .construct name => .constructEmpty ⟨earlyEntry.module, name⟩

def atomBound : Slice0.Atom → Nat
  | .lit _ => 0
  | .var x => x.id + 1

def StraightExpr.variableBound : StraightExpr → Nat
  | .scalar (.atom a) => atomBound a
  | .scalar (.add l r) => max (atomBound l) (atomBound r)
  | .move x => x.id + 1
  | .construct _ => 0

def StraightBinding.descriptor : StraightBinding → Own.Descriptor
  | .slice0 _ | .bind _ .u8 _ => ⟨.int .u8, true, false⟩
  | .bind _ (.nominal _) _ => ⟨.unit, false, false⟩
  | .destructure .. => ⟨.unit, true, false⟩

def StraightBinding.bound (b : StraightBinding) : Nat :=
  max ((b.destination.map (·.id + 1)).getD 0) b.rhs.variableBound

def StraightEnd.variableBound : StraightEnd → Nat
  | .ret atom _ => atomBound atom
  | .abort => 0

/-- Each variable occurrence is within the dense prefix built by source preparation. -/
def StraightProgram.KeysCovered (p : StraightProgram) : Prop :=
  (∀ row ∈ p.bindings, row.statement.bound ≤ p.bindings.length) ∧
    p.ending.variableBound ≤ p.bindings.length

def StraightProgram.freshBase (p : StraightProgram) : Nat :=
  p.bindings.foldr (fun b n => max b.statement.bound n)
    (match p.ending with | .ret a _ => atomBound a | .abort => 0)

def StraightBinding.target (b : StraightBinding) (fresh position : Nat) : Var :=
  b.destination.getD ⟨fresh + position⟩

def StraightBinding.expression (b : StraightBinding) : EarlyExpr :=
  match b with
  | .destructure name rhs => .consumeEmpty ⟨earlyEntry.module, name⟩ rhs.integrated
  | _ => b.rhs.integrated

def StraightProgram.owners (fresh : Nat) : List LocatedStraightBinding → Nat → AList Var Own.Descriptor
  | [], _ => []
  | b :: rest, i => (b.statement.target fresh i, b.statement.descriptor) :: owners fresh rest (i + 1)

def StraightEnd.toCore (ending : StraightEnd) (site : SiteId) : Terminator :=
  match ending with
  | .ret a _ => .ret a.toCore
  | .abort => .abort site

def StraightEnd.machine {slice owners decls} (ending : StraightEnd) (site : SiteId) :
    Exec.Stmt ((sliceLanguage slice).instrumented owners decls) :=
  match ending with
  | .ret a _ => .ret (.read (earlyOperand a)) site
  | .abort => .abort site

def StraightProgram.machineBody {slice owners decls} (fresh : Nat)
    (ending : Exec.Stmt ((sliceLanguage slice).instrumented owners decls)) :
    List LocatedStraightBinding → Nat → Exec.Stmt ((sliceLanguage slice).instrumented owners decls)
  | [], _ => ending
  | b :: rest, i => .seq (.bind (b.statement.target fresh i) b.statement.expression ⟨i⟩)
      (machineBody fresh ending rest (i + 1))

/-- Build the machine from the located syntax inspected by admission. Synthetic
destinations are above all source reads and writes, including unbound reads. -/
def AdmissionView.execution (v : AdmissionView) : MachineProgram (sliceLanguage v.slice) :=
  let p := v.located
  let ownership := StraightProgram.owners p.freshBase p.bindings 0
  let body := StraightProgram.machineBody p.freshBase
    (p.ending.machine (slice := v.slice) (owners := ownership) (decls := p.decls) p.endingOrigin.1) p.bindings 0
  ⟨ownership, p.decls, ⟨[(earlyEntry, ⟨[], .scalar (.int .u8), ⟨0⟩, body⟩)]⟩,
    earlyEntry, p.bindingOrigins ++ [p.endingOrigin]⟩

/-- A fragment carries its canonical syntax once. General Exec functions use
the integrated constructor and need their own slice's admission rules. -/
inductive Payload (language : CoreLanguage) where
  | straightLine (v : AdmissionView) (instanceEq : language = sliceLanguage v.slice)
  | integrated (machine : MachineProgram language)

def Payload.execution {language} : Payload language → MachineProgram language
  | .straightLine v eq => eq.symm ▸ v.execution
  | .integrated machine => machine

abbrev MachineProgram.machine {language : CoreLanguage} (payload : MachineProgram language) : Exec.Operands :=
  language.instrumented payload.ownership payload.declarations

def CoreLanguage.emptyStore (language : CoreLanguage) : Own.Store language.operands.Store :=
  ⟨language.hybridStore.symm ▸ (⟨[], Mem.Memory.empty⟩ : Hybrid.State), {}⟩

/-- Hosted Core starts at the program's entry with no language arguments,
cells or outstanding loans. -/
def MachineProgram.initial? {language : CoreLanguage} (payload : MachineProgram language) :
    Option (Exec.Config payload.machine) := do
  let fn ← AList.lookup payload.body.fns payload.entry
  if fn.params.isEmpty then Exec.enter fn [] language.emptyStore else none

def MachineProgram.initial {language : CoreLanguage} (payload : MachineProgram language) :
    Exec.Config payload.machine :=
  payload.initial?.getD ⟨.refused, [], language.emptyStore, []⟩

def stmtOperations {O : Exec.Operands} : Exec.Stmt O → List (SiteId × CoreOperation O)
  | .bind _ e site | .assign _ e site | .ret e site => [(site, .expression e)]
  | .cond e yes no site => (site, .expression e) :: stmtOperations yes ++ stmtOperations no
  | .loop _ cond test body site => (site, .expression test) :: stmtOperations cond ++ stmtOperations body
  | .call _ fn args site | .defer fn args site => [(site, .call fn args)]
  | .prim _ op args site => [(site, .primitive op args)]
  | .seq first rest => stmtOperations first ++ stmtOperations rest
  | .block _ body => stmtOperations body
  | .abort site => [(site, .abort)]
  | _ => []

def MachineProgram.operations {language : CoreLanguage} (payload : MachineProgram language) :
    List (SiteId × CoreOperation language.operands) :=
  payload.body.fns.flatMap fun (_, fn) =>
    (stmtOperations fn.body).map fun (site, op) => (site, match op with
      | .expression e => .expression e
      | .call fn args => .call fn args
      | .primitive p args => .primitive p args
      | .abort => .abort)

def MachineProgram.activeOperation {language : CoreLanguage} (payload : MachineProgram language)
    (state : Exec.Config payload.machine) : Option (SiteId × CoreOperation language.operands) :=
  match state.ctrl, state.frames with
  | .exec (.bind _ e site), _ | .exec (.assign _ e site), _ | .exec (.ret e site), _
  | .exec (.cond e _ _ site), _ | .done, .test _ _ e _ site _ :: _ =>
    some (site, .expression e)
  | .exec (.call _ fn args site), _ => some (site, .call fn args)
  | .exec (.prim _ p args site), _ => some (site, .primitive p args)
  | _, _ => none

/-- A canonical packed key aligned with the numeric occurrence used by the reference syntax. -/
abbrev KeyFor (x : Var) := { key : PackedVar // key.identity = x }

def AtomKey : Atom → Type
  | .copy x | .move x => KeyFor x
  | .int .. | .bool .. => Unit

/-- Keys in operand order, indexed by the reference operand sequence. -/
inductive AtomKeys : List Atom → Type where
  | nil : AtomKeys []
  | cons {atom rest} : AtomKey atom → AtomKeys rest → AtomKeys (atom :: rest)

def AtomKeys.head {atom : Atom} {rest : List Atom} : AtomKeys (atom :: rest) → AtomKey atom
  | .cons key _ => key

def AtomKeys.tail {atom : Atom} {rest : List Atom} : AtomKeys (atom :: rest) → AtomKeys rest
  | .cons _ keys => keys

def straightAtoms : StraightExpr → List Atom
  | .scalar (.atom atom) => [atom.toCore]
  | .scalar (.add left right) => [left.toCore, right.toCore]
  | .move x => [.move x]
  | .construct _ => []

abbrev ExprKeys (expr : StraightExpr) := AtomKeys (straightAtoms expr)

def BindingKey (binder : Option Var) : Type :=
  match binder with
  | none => Unit
  | some x => KeyFor x

abbrev BindingKeys (binding : StraightBinding) :=
  BindingKey binding.destination × ExprKeys binding.rhs

def EndKey : StraightEnd → Type
  | .ret atom _ => AtomKey atom.toCore
  | .abort => Unit

/-- The reference row and the keys for its binder and operands. Their indices
tie every key to the occurrence whose numeric identity appears in diagnostics. -/
structure PackedBinding where
  located : LocatedStraightBinding
  keys : BindingKeys located.statement

/-- A packed body projects back to exactly the located syntax it was built from. -/
structure PackedBody (body : StraightProgram) where
  bindings : List PackedBinding
  projection : bindings.map PackedBinding.located = body.bindings
  ending : EndKey body.ending

private def rawKey (x : Var) : WorkM (KeyFor x) :=
  (IndexedContext.packVar x).attach.bind fun ⟨key, same⟩ =>
    pure ⟨key, same ▸ IndexedContext.packVar_identity x⟩

private def AtomEligible (eligible : Var → Prop) : Atom → Prop
  | .copy x | .move x => eligible x
  | .int .. | .bool .. => True

private def DestinationEligible (eligible : Var → Prop) : Option Var → Prop
  | some x => eligible x
  | none => True

private def BindingEligible (eligible : Var → Prop) (binding : StraightBinding) : Prop :=
  DestinationEligible eligible binding.destination ∧
    ∀ atom ∈ straightAtoms binding.rhs, AtomEligible eligible atom

private def EndEligible (eligible : Var → Prop) : StraightEnd → Prop
  | .ret atom _ => AtomEligible eligible atom.toCore
  | .abort => True

private abbrev KeyProducer (eligible : Var → Prop) :=
  (x : Var) → eligible x → WorkM (KeyFor x)

private def packAtomKey {eligible : Var → Prop} (resolve : KeyProducer eligible) :
    (atom : Atom) → AtomEligible eligible atom → WorkM (AtomKey atom)
  | .copy x, valid | .move x, valid => resolve x valid
  | .int .., _ | .bool .., _ => pure ()

private def packAtomKeys {eligible : Var → Prop} (resolve : KeyProducer eligible) :
    (atoms : List Atom) → (∀ atom ∈ atoms, AtomEligible eligible atom) → WorkM (AtomKeys atoms)
  | [], _ => pure .nil
  | atom :: rest, valid => (packAtomKey resolve atom (valid atom List.mem_cons_self)).bind fun key =>
    (packAtomKeys resolve rest (fun item included => valid item (List.mem_cons_of_mem _ included))).bind fun keys =>
      pure (.cons key keys)

private def packDestination {eligible : Var → Prop} (resolve : KeyProducer eligible) :
    (binder : Option Var) → DestinationEligible eligible binder → WorkM (BindingKey binder)
  | none, _ => pure ()
  | some x, valid => resolve x valid

private def packBindingKeys {eligible : Var → Prop} (resolve : KeyProducer eligible)
    (binding : StraightBinding) (valid : BindingEligible eligible binding) : WorkM (BindingKeys binding) :=
  (packDestination resolve binding.destination valid.1).bind fun key =>
    (packAtomKeys resolve (straightAtoms binding.rhs) valid.2).bind fun atoms => pure (key, atoms)

private def packEndKey {eligible : Var → Prop} (resolve : KeyProducer eligible) :
    (ending : StraightEnd) → EndEligible eligible ending → WorkM (EndKey ending)
  | .ret atom _, valid => packAtomKey resolve atom.toCore valid
  | .abort, _ => pure ()

private def packBindingsFrom {eligible : Var → Prop} (resolve : KeyProducer eligible) :
    (rows : List LocatedStraightBinding) → (∀ row ∈ rows, BindingEligible eligible row.statement) →
      WorkM (List PackedBinding) → WorkM (List PackedBinding)
  | [], _, acc => acc.bind WorkM.reverse
  | row :: rest, valid, acc =>
    let next := acc.bind fun packed =>
      (WorkM.charge 1).bind fun _ =>
        (packBindingKeys resolve row.statement (valid row List.mem_cons_self)).bind fun keys =>
          pure (⟨row, keys⟩ :: packed)
    packBindingsFrom resolve rest (fun item included => valid item (List.mem_cons_of_mem _ included)) next

private theorem packBindingsFrom_projection {eligible : Var → Prop} (resolve : KeyProducer eligible)
    (rows : List LocatedStraightBinding) (valid : ∀ row ∈ rows, BindingEligible eligible row.statement)
    (acc : WorkM (List PackedBinding)) :
    (packBindingsFrom resolve rows valid acc).result.map PackedBinding.located =
      acc.result.reverse.map PackedBinding.located ++ rows := by
  induction rows generalizing acc with
  | nil => simp [packBindingsFrom, WorkM.bind]
  | cons row rest ih =>
    simp [packBindingsFrom, ih, WorkM.bind, WorkM.pure, Pure.pure, List.reverse_cons, List.append_assoc]

private def packBindings {eligible : Var → Prop} (resolve : KeyProducer eligible)
    (rows : List LocatedStraightBinding) (valid : ∀ row ∈ rows, BindingEligible eligible row.statement) :
    WorkM { packed : List PackedBinding // packed.map PackedBinding.located = rows } :=
  (packBindingsFrom resolve rows valid (pure [])).attach.bind fun ⟨packed, produced⟩ =>
    pure ⟨packed, produced ▸ by exact packBindingsFrom_projection resolve rows valid (pure [])⟩

private def packBody {eligible : Var → Prop} (resolve : KeyProducer eligible)
    (body : StraightProgram) (rows : ∀ row ∈ body.bindings, BindingEligible eligible row.statement)
    (terminal : EndEligible eligible body.ending) : WorkM (PackedBody body) :=
  (packBindings resolve body.bindings rows).bind fun ⟨packedRows, projects⟩ =>
    (packEndKey resolve body.ending terminal).bind fun ending =>
      pure ⟨packedRows, projects, ending⟩

/-- Pack arbitrary numeric identities, including sparse and unbound identities.
The adapter charges every conversion before returning the packed body. -/
def StraightProgram.packRawWithWork (body : StraightProgram) : WorkM (PackedBody body) :=
  packBody (eligible := fun _ => True) (fun x _ => rawKey x) body
    (fun row _ => ⟨by cases row.statement.destination <;> trivial, fun atom _ => by cases atom <;> trivial⟩)
    (by cases body.ending with | abort => trivial | ret atom _ => cases atom <;> trivial)

private def atomPackingCost (charge : Var → Nat) : Atom → Nat
  | .copy x | .move x => charge x
  | .int .. | .bool .. => 0

private def bindingPackingCost (charge : Var → Nat) (row : LocatedStraightBinding) : Nat :=
  2 + (row.statement.destination.map charge).getD 0 +
    ((straightAtoms row.statement.rhs).map (atomPackingCost charge)).sum

private def endingPackingCost (charge : Var → Nat) : StraightEnd → Nat
  | .ret atom _ => atomPackingCost charge atom.toCore
  | .abort => 0

private def StraightProgram.packingCost (body : StraightProgram) (charge : Var → Nat) : Nat :=
  (body.bindings.map (bindingPackingCost charge)).sum + endingPackingCost charge body.ending

/-- One visit and one reversal tick per binding, plus the encoder's charge at each variable
occurrence, including the returning operand. -/
def StraightProgram.rawPackingCost (body : StraightProgram) : Nat :=
  body.packingCost IndexedContext.keyBudget

private theorem packBody_cost {eligible : Var → Prop} (resolve : KeyProducer eligible)
    (charge : Var → Nat) (exactCost : ∀ x valid, (resolve x valid).cost = charge x)
    (body : StraightProgram) (rows : ∀ row ∈ body.bindings, BindingEligible eligible row.statement)
    (terminal : EndEligible eligible body.ending) :
    (packBody resolve body rows terminal).cost = body.packingCost charge := by
  have atomCost (atom : Atom) (valid : AtomEligible eligible atom) :
      (packAtomKey resolve atom valid).cost = atomPackingCost charge atom := by
    cases atom <;> first | exact exactCost _ _ | rfl
  have atomsCost (atoms : List Atom) (valid : ∀ atom ∈ atoms, AtomEligible eligible atom) :
      (packAtomKeys resolve atoms valid).cost = (atoms.map (atomPackingCost charge)).sum := by
    induction atoms with
    | nil => rfl
    | cons atom rest ih =>
      simp [packAtomKeys, WorkM.bind, WorkM.pure, Pure.pure, atomCost, ih]
  have binderCost (binder : Option Var) (valid : DestinationEligible eligible binder) :
      (packDestination resolve binder valid).cost = (binder.map charge).getD 0 := by
    cases binder <;> first | exact exactCost _ _ | rfl
  have rowsFromCost (rows : List LocatedStraightBinding) (valid : ∀ row ∈ rows, BindingEligible eligible row.statement)
      (acc : WorkM (List PackedBinding)) :
      (packBindingsFrom resolve rows valid acc).cost =
        acc.cost + acc.result.length + (rows.map (bindingPackingCost charge)).sum := by
    induction rows generalizing acc with
    | nil => simp [packBindingsFrom, WorkM.bind]
    | cons row rest ih =>
      simp only [packBindingsFrom, ih, packBindingKeys, bindingPackingCost, WorkM.bind, WorkM.charge, WorkM.pure,
        Pure.pure, binderCost, atomsCost, List.length_cons, List.map_cons, List.sum_cons]
      omega
  have rowsCost (rows : List LocatedStraightBinding) (valid : ∀ row ∈ rows, BindingEligible eligible row.statement) :
      (packBindings resolve rows valid).cost = (rows.map (bindingPackingCost charge)).sum := by
    simp [packBindings, WorkM.attach, WorkM.bind, WorkM.pure, Pure.pure, rowsFromCost]
  have endCost (ending : StraightEnd) (valid : EndEligible eligible ending) :
      (packEndKey resolve ending valid).cost = endingPackingCost charge ending := by
    cases ending with
    | ret atom _ => exact atomCost atom.toCore valid
    | abort => rfl
  simp [packBody, StraightProgram.packingCost, WorkM.bind, WorkM.pure, Pure.pure, rowsCost, endCost]

theorem StraightProgram.packRawWithWork_cost (body : StraightProgram) :
    body.packRawWithWork.cost = body.rawPackingCost :=
  packBody_cost _ _ (fun _ _ => rfl) _ _ _

private theorem scalarAtom_eligible {atom : Slice0.Atom} {limit : Nat} (fits : atomBound atom ≤ limit) :
    AtomEligible (fun x => x.id < limit) atom.toCore := by
  cases atom
  · trivial
  · exact fits

private theorem straightAtom_eligible {expr : StraightExpr} {limit : Nat}
    (fits : expr.variableBound ≤ limit) (atom : Atom) (included : atom ∈ straightAtoms expr) :
    AtomEligible (fun x => x.id < limit) atom := by
  cases expr with
  | scalar expr =>
    cases expr with
    | atom read =>
      simp only [straightAtoms, List.mem_singleton] at included
      subst atom
      exact scalarAtom_eligible fits
    | add left right =>
      have both := Nat.max_le.mp fits
      simp [straightAtoms] at included
      rcases included with rfl | rfl
      · exact scalarAtom_eligible both.1
      · exact scalarAtom_eligible both.2
  | move x =>
    simp only [straightAtoms, List.mem_singleton] at included
    subst atom
    exact fits
  | construct => contradiction

private def StraightProgram.packDense (body : StraightProgram) (covered : body.KeysCovered)
    (vars : PackedVars) (size : vars.keys.size = body.bindings.length) : WorkM (PackedBody body) :=
  packBody (eligible := fun x => x.id < body.bindings.length)
    (fun x fits => vars.get x (size ▸ fits)) body
    (fun row included => by
      obtain ⟨dest, operands⟩ := Nat.max_le.mp (covered.1 row included)
      refine ⟨?_, fun atom mem => straightAtom_eligible operands atom mem⟩
      generalize shape : row.statement.destination = destination at dest
      cases destination
      · trivial
      · exact Nat.lt_of_succ_le dest)
    (by
      have fits := covered.2
      cases shape : body.ending with
      | ret atom _ => rw [shape] at fits; exact scalarAtom_eligible fits
      | abort => trivial)

private theorem StraightProgram.packDense_cost (body : StraightProgram) (covered : body.KeysCovered)
    (vars : PackedVars) (size : vars.keys.size = body.bindings.length) :
    (body.packDense covered vars size).cost ≤ 5 * body.bindings.length + 1 := by
  have cost := packBody_cost (eligible := fun x => x.id < body.bindings.length)
    (fun x fits => vars.get x (size ▸ fits)) (fun _ => 1) (fun _ _ => rfl) body
  unfold packDense
  rw [cost]
  have rowsCost (rows : List LocatedStraightBinding) :
      (rows.map (bindingPackingCost (fun _ => 1))).sum ≤ 5 * rows.length := by
    induction rows with
    | nil => decide
    | cons row rest ih =>
      have destination : (row.statement.destination.map (fun _ => 1)).getD 0 ≤ 1 := by
        cases row.statement.destination <;> simp
      have atomCost (atom : Atom) : atomPackingCost (fun _ => 1) atom ≤ 1 := by cases atom <;> simp [atomPackingCost]
      have ops : ((straightAtoms row.statement.rhs).map (atomPackingCost (fun _ => 1))).sum ≤ 2 := by
        cases eq : row.statement.rhs with
        | scalar expr =>
          cases expr with
          | atom read =>
            have head := atomCost read.toCore
            simp only [straightAtoms, List.map_cons, List.map_nil, List.sum_cons, List.sum_nil]
            omega
          | add left right =>
            have lhs := atomCost left.toCore
            have rhs := atomCost right.toCore
            simp only [straightAtoms, List.map_cons, List.map_nil, List.sum_cons, List.sum_nil]
            omega
        | move => simp [straightAtoms, atomPackingCost]
        | construct => simp [straightAtoms]
      simp only [List.length_cons, List.map_cons, List.sum_cons, bindingPackingCost]
      omega
  have rows := rowsCost body.bindings
  unfold packingCost
  cases body.ending with
  | ret atom _ => cases atom <;> simp [endingPackingCost, atomPackingCost, Slice0.Atom.toCore] <;> omega
  | abort => exact Nat.le_trans (by simpa [endingPackingCost] using rows) (Nat.le_succ _)

private theorem atomKey_eq (atom : Atom) (left right : AtomKey atom) : left = right := by
  cases atom with
  | int | bool => cases left; cases right; rfl
  | copy | move => exact Subtype.ext (PackedVar.eq_of_identity (left.property.trans right.property.symm))

private theorem atomKeys_eq (atoms : List Atom) (left right : AtomKeys atoms) : left = right := by
  induction atoms with
  | nil => cases left; cases right; rfl
  | cons atom rest ih =>
    cases left with
    | cons leftKey leftTail =>
      cases right with
      | cons rightKey rightTail =>
        rw [atomKey_eq atom leftKey rightKey, ih leftTail rightTail]

private theorem bindingKey_eq (binder : Option Var) (left right : BindingKey binder) : left = right := by
  cases binder
  · cases left; cases right; rfl
  · exact Subtype.ext (PackedVar.eq_of_identity (left.property.trans right.property.symm))

private theorem packedBindings_eq {left right : List PackedBinding}
    (same : left.map PackedBinding.located = right.map PackedBinding.located) : left = right := by
  induction left generalizing right with
  | nil => cases right <;> simp_all
  | cons head tail ih =>
    cases right with
    | nil => simp at same
    | cons other rest =>
      obtain ⟨head, leftKeys⟩ := head
      obtain ⟨other, rightKeys⟩ := other
      simp only [List.map_cons, List.cons.injEq] at same
      obtain ⟨rfl, same⟩ := same
      have keys : leftKeys = rightKeys :=
        Prod.ext (bindingKey_eq _ leftKeys.1 rightKeys.1) (atomKeys_eq _ leftKeys.2 rightKeys.2)
      rw [keys, ih same]

instance (body : StraightProgram) : Subsingleton (PackedBody body) where
  allEq left right := by
    obtain ⟨leftRows, projectsL, leftEnd⟩ := left
    obtain ⟨rightRows, projectsR, rightEnd⟩ := right
    obtain rfl := packedBindings_eq (projectsL.trans projectsR.symm)
    have endEq (ending : StraightEnd) (left right : EndKey ending) : left = right := by
      cases ending with
      | ret atom _ => exact atomKey_eq atom.toCore left right
      | abort => cases left; cases right; rfl
    cases endEq body.ending leftEnd rightEnd
    rfl

def Payload.Keys {language : CoreLanguage} : Payload language → Type
  | .straightLine view _ => PackedBody view.located
  | .integrated _ => Unit

structure CoreInput (language : CoreLanguage) where
  project : Project
  slice : Slice
  payload : Payload language
  keys : payload.Keys

def AdmissionView.buildPackedVars (view : AdmissionView) : WorkM PackedVars :=
  match view with
  | .zero body => PackedVars.build body.bindings
  | .one body => PackedVars.build body.bindings

theorem AdmissionView.buildPackedVars_size (view : AdmissionView) :
    view.buildPackedVars.result.keys.size = view.located.bindings.length := by
  cases view <;> simp [buildPackedVars, located, PackedVars.build_size]

/-- The proof-facing projection of the source producer's Core carrier. -/
def CoreInput.ofPrepared {language : CoreLanguage} (project : Project) (view : AdmissionView)
    (compatible : language = sliceLanguage view.slice) : CoreInput language :=
  ⟨project, view.slice, .straightLine view compatible,
    view.located.packRawWithWork.result⟩

@[simp] theorem CoreInput.ofPrepared_slice {language : CoreLanguage} (project : Project)
    (view : AdmissionView) (compatible : language = sliceLanguage view.slice) :
    (ofPrepared project view compatible).slice = view.slice := rfl

def CoreInput.machineProgram {language} (input : CoreInput language) := input.payload.execution

def CoreInput.ArgumentsWF {language : CoreLanguage} (input : CoreInput language) : Prop :=
  ∀ site op, (site, op) ∈ input.machineProgram.operations →
    match op with
    | .call _ args | .primitive _ args => ∀ expr ∈ args, (language.argumentRead expr).isSome
    | _ => True

def CoreInput.LocationsWF {language : CoreLanguage} (input : CoreInput language) : Prop :=
  (List.map Prod.fst input.machineProgram.origins).Nodup ∧
  (List.map Prod.fst input.machineProgram.operations).Nodup ∧
  (List.map (fun (entry : SiteId × Origin) => entry.2.evidenceKey) input.machineProgram.origins).Nodup ∧
  (∀ site op, (site, op) ∈ input.machineProgram.operations →
    ∃ origin, AList.lookup input.machineProgram.origins site = some origin) ∧
  (∀ state events kind site, Exec.Steps input.machineProgram.body input.machineProgram.initial events state →
    state.final? = some (.trapped kind site) →
    ∃ origin, AList.lookup input.machineProgram.origins site = some origin) ∧
  ∀ (site : SiteId) (origin : Origin), (site, origin) ∈ input.machineProgram.origins →
    site = origin.operation ∧ ∃ span, origin.lexical.Binds input.project span

/-- A Slice 0 binding carries one written span per Core read, so its located view has one operand
slot per read. -/
theorem AdmissionView.zero_slotsWF (p : EarlyProgram) :
    ∀ b ∈ (AdmissionView.zero p).located.bindings, b.SlotsWF := by
  intro b hb
  obtain ⟨⟨⟨_, e⟩, _, _, _, _⟩, -, rfl⟩ := List.mem_map.mp hb
  cases e <;> exact ⟨rfl, nofun⟩

/-- Diagnostic spans in addition to the machine's operation origins: every binding has one operand
slot per Core read, and every declaration, binder, result and operand span binds in the project. -/
def CoreInput.DiagnosticLocationsWF {language} (input : CoreInput language) : Prop :=
  match input.payload with
  | .integrated _ => True
  | .straightLine v _ =>
    (∀ b ∈ v.located.bindings, b.SlotsWF) ∧
    ∀ location ∈ v.located.diagnosticSpans, ∃ span, (surfaceFileSpan location).Binds input.project span

def CoreInput.WF {language : CoreLanguage} (input : CoreInput language) : Prop :=
  input.LocationsWF ∧ input.ArgumentsWF ∧ input.DiagnosticLocationsWF

/-- A discharge identifies an exact operation, ordered typed operands and obligation.
The enclosing set belongs to the exact Core payload and its checking context. -/
structure Discharge (language : CoreLanguage) where
  operation : SiteId
  key : StableKey
  obligation : ObligationId
  trap : TrapKind
  operands : List (language.operands.Ty × OperandRead)

/-- An operation can have several independent conditions, such as divisor nonzero and
the signed division overflow guard. Each obligation appears once. -/
abbrev Discharges (language : CoreLanguage) := AList SiteId (List (Discharge language))

def Discharges.Contains {language : CoreLanguage} (discharges : Discharges language)
    (site : SiteId) (d : Discharge language) : Prop :=
  ∃ group, (site, group) ∈ discharges ∧ d ∈ group

structure Admitted (language : CoreLanguage) where
  core : CoreInput language
  discharges : Discharges language

/-- Exact equality to the fragment constructor determines all program data and spans. -/
def AdmissionView.Represents {language} (v : AdmissionView) (i : CoreInput language) : Prop :=
  i.slice = v.slice ∧ ∃ eq, i.payload = .straightLine v eq

/-- A well-formed input's straight-line view has one operand slot per read. -/
theorem AdmissionView.Represents.slotsWF {language} {v : AdmissionView} {i : CoreInput language}
    (hv : v.Represents i) (wf : i.DiagnosticLocationsWF) : ∀ b ∈ v.located.bindings, b.SlotsWF := by
  obtain ⟨_, _, hp⟩ := hv
  unfold CoreInput.DiagnosticLocationsWF at wf
  rw [hp] at wf
  exact wf.1

inductive BridgeRefusal where
  | unsupportedSlice (slice : Slice)
  | sliceMismatch (expected actual : Slice)
  | outsideFragment

/-- Structural bridge failures are explicit at execution time. A validated stage
on its declared domain can refuse only with a justified checker diagnostic. -/
inductive AdmissionFailure where
  | fragment (reason : BridgeRefusal)
  | missingLocation (reason : Admission.Refusal)
  | unmappedEvidence
  | refused (diagnostic : RefusalCause)

def CoreInput.decode {language} (i : CoreInput language) : Except BridgeRefusal AdmissionView :=
  let failure := if i.slice.val > 1 then BridgeRefusal.unsupportedSlice i.slice else .outsideFragment
  match i.payload with
  | .integrated _ => .error failure
  | .straightLine v _ => if i.slice = v.slice then .ok v else .error failure

@[simp] theorem CoreInput.ofPrepared_decode {language : CoreLanguage} (project : Project)
    (view : AdmissionView) (compatible : language = sliceLanguage view.slice) :
    (ofPrepared project view compatible).decode = .ok view := by
  simp [ofPrepared, decode]

theorem CoreInput.decode_iff {language} (i : CoreInput language) (v : AdmissionView) :
    i.decode = .ok v ↔ v.Represents i := by
  constructor
  · intro h
    cases code : i.payload with
    | integrated _ => simp [decode, code] at h
    | straightLine w eq =>
      by_cases same : i.slice = w.slice
      · simp [decode, code, same] at h
        subst w
        exact ⟨same, eq, code⟩
      · simp [decode, code, same] at h
  · rintro ⟨same, eq, code⟩
    simp [decode, code, same]

theorem AdmissionView.unique {language} {i : CoreInput language} {v w : AdmissionView}
    (hv : v.Represents i) (hw : w.Represents i) : v = w :=
  Except.ok.inj (((i.decode_iff v).2 hv).symm.trans ((i.decode_iff w).2 hw))

/-- Reject malformed payload tags and return the checked view with its own keys. -/
def CoreInput.decodePacked {language} (input : CoreInput language) :
    Except BridgeRefusal (Σ view : AdmissionView, PackedBody view.located) :=
  let failure := if input.slice.val > 1 then BridgeRefusal.unsupportedSlice input.slice else .outsideFragment
  match payloadEq : input.payload with
  | .integrated _ => .error failure
  | .straightLine view _eq =>
    if input.slice = view.slice then
      .ok ⟨view, Eq.mp (congrArg Payload.Keys payloadEq) input.keys⟩
    else .error failure

theorem CoreInput.decodePacked_projection {language} (input : CoreInput language) :
    input.decodePacked.map Sigma.fst = input.decode := by
  obtain ⟨project, slice, payload, keys⟩ := input
  cases payload with
  | integrated => rfl
  | straightLine view eq =>
    simp only [decodePacked, decode]
    split <;> rfl

def CoreInput.InFragment {language} (input : CoreInput language) : Prop :=
  ∃ view : AdmissionView, view.Represents input

def CoreInput.StaticallyTyped {language} (input : CoreInput language) : Prop :=
  ∃ view : AdmissionView, view.Represents input ∧ Admission.StaticallyTyped view.program

/-- Both entries require all static judgments, including the ordinary use
and linear discharge checks at the terminator. Only arithmetic evidence varies. -/
def CoreInput.UncheckedWF {language} (input : CoreInput language) : Prop :=
  input.WF ∧ input.StaticallyTyped ∧ ∃ v : AdmissionView, v.Represents input ∧
    BodyOkWith ArithmeticPolicy.runtime.permits v.program.decls [] v.program.body v.program.ending

def CoreInput.Accepted {language} (input : CoreInput language) : Prop :=
  input.UncheckedWF ∧ ∃ view : AdmissionView, view.Represents input ∧ Checked view.program

private def AdmissionView.context : AdmissionView → CoreContext
  | .zero _ => .slice0
  | .one p => match p.ending with
    | .ret .. => .returning
    | .abort => .aborting

/-! ### Typed refusal selectors

A Core refusal's spans are selected, never searched for: the obligation that fails names the
written occurrence (`Admission.Locus`) its primary span comes from, and each labelled related span
names its own. `StraightProgram.locate` resolves an occurrence in the located program, so a span can
only be the one at the selected occurrence. -/

/-- A written occurrence in a located straight-line program. -/
inductive WrittenOccurrence where
  /-- The name of the struct declaration at an index. -/
  | declaration (index : Nat)
  /-- The binder written at a body position. -/
  | binder (position : Nat)
  /-- The operation at a body position; the ending at the position after the last binding. -/
  | operation (position : Nat)
  /-- The written operand of a Core read of the operation at a position, by read order. -/
  | operand (position slot : Nat)
  /-- The struct name of the constructor at a body position. -/
  | constructorName (position : Nat)
  /-- The type annotation at a body position. A located program keeps no annotation spans: only
  preparation refuses there, and it renders its refusal at the written annotation itself. -/
  | annotation (position : Nat)
  /-- The binder that introduced a local. -/
  | binding (x : Var)
  deriving DecidableEq

/-- The Core reads of the operation at a position, each with its operand slot, in read order. -/
def StraightProgram.readsAt (p : StraightProgram) (position : Nat) : List (ConcreteSpec.Atom × Surface0.Span) :=
  if position = p.bindings.length then
    match p.ending with
    | .ret a result => [(a.toCore, result)]
    | .abort => []
  else (p.bindings[position]?.map fun b => b.statement.reads.zip b.operandSpans).getD []

/-- An indexed read distinguishes the slot immediately after the last row
from indices beyond it. The work counts the visited cells or empty case. -/
private def rowWithWork {α : Type} : List α → Nat → WorkM Unit → WorkM (Option α × Bool)
  | [], 0, work => work.bind fun _ => (WorkM.charge 1).bind fun _ => pure (none, true)
  | [], _ + 1, work => work.bind fun _ => (WorkM.charge 1).bind fun _ => pure (none, false)
  | row :: _, 0, work => work.bind fun _ => (WorkM.charge 1).bind fun _ => pure (some row, false)
  | _ :: tail, n + 1, work => rowWithWork tail n (work.bind fun _ => WorkM.charge 1)

private theorem rowWithWork_value {α : Type} (xs : List α) (n : Nat) (work : WorkM Unit) :
    (rowWithWork xs n work).result.1 = xs[n]? := by
  induction xs generalizing n work with
  | nil => cases n <;> rfl
  | cons x xs ih => cases n <;> simp [rowWithWork, ih, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]

private theorem rowWithWork_end {α : Type} (xs : List α) (n : Nat) (work : WorkM Unit) :
    (rowWithWork xs n work).result.2 = decide (n = xs.length) := by
  induction xs generalizing n work with
  | nil => cases n <;> rfl
  | cons x xs ih => cases n <;> simp [rowWithWork, ih, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]

private theorem rowWithWork_work {α : Type} (xs : List α) (n : Nat) (work : WorkM Unit) :
    (rowWithWork xs n work).cost ≤ work.cost + xs.length + 1 := by
  induction xs generalizing n work with
  | nil => cases n <;> exact Nat.le_refl _
  | cons x xs ih =>
    cases n with
    | zero => simp [rowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    | succ n =>
      have tail := ih n (work.bind fun _ => WorkM.charge 1)
      simp only [rowWithWork, WorkM.bind, WorkM.charge, List.length_cons] at tail ⊢
      omega

def StraightBinding.destinationWidth (binding : StraightBinding) : Nat :=
  (binding.destination.map fun x => x.id.log2 + 1).getD 0

def StraightProgram.destinationWidths (program : StraightProgram) : Nat :=
  (program.bindings.map (·.statement.destinationWidth)).sum

/-- The width check bounds the identity comparison by the width of the
candidate. A diagnostic naming a wider variable still scans the rows once. -/
private def hasBinding (x : Var) (candidate : Option Var) : Bool :=
  candidate.any fun y => y.id.log2 == x.id.log2 && y == x

private theorem hasBinding_eq (x : Var) (candidate : Option Var) :
    hasBinding x candidate = (candidate == some x) := by
  cases candidate with
  | none => rfl
  | some y =>
    by_cases same : y = x
    · subst y; simp [hasBinding]
    · have unequal : (y == x) = false := by simp [same]
      simp [hasBinding, unequal]

private def findBindingWithWork (x : Var) :
    List LocatedStraightBinding → WorkM Unit → WorkM (Option Surface0.Span)
  | [], work => work.bind fun _ => (WorkM.charge 1).bind fun _ => pure none
  | row :: rest, work =>
    let spent := work.bind fun _ => WorkM.charge (row.statement.destinationWidth + 1)
    if hasBinding x row.statement.destination then spent.bind fun _ => pure (some row.declarationSpan)
    else findBindingWithWork x rest spent

private theorem findBindingWithWork_result (x : Var) (bindings : List LocatedStraightBinding)
    (work : WorkM Unit) :
    (findBindingWithWork x bindings work).result =
      (bindings.find? (fun b => b.statement.destination == some x)).map (·.declarationSpan) := by
  induction bindings generalizing work with
  | nil => rfl
  | cons row rest ih =>
    simp only [findBindingWithWork, hasBinding_eq, List.find?_cons]
    split <;> simp [*, Option.map, WorkM.bind, Pure.pure, WorkM.pure]

private theorem findBindingWithWork_work_le (x : Var) (bindings : List LocatedStraightBinding)
    (work : WorkM Unit) :
    (findBindingWithWork x bindings work).cost ≤
      work.cost + bindings.length + (bindings.map (·.statement.destinationWidth)).sum + 1 := by
  induction bindings generalizing work with
  | nil => exact Nat.le_refl _
  | cons row rest ih =>
    simp only [findBindingWithWork, List.length_cons, List.map_cons, List.sum_cons]
    split
    · simp only [WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
      omega
    · have tail := ih (work.bind fun _ => WorkM.charge (row.statement.destinationWidth + 1))
      simp only [WorkM.bind, WorkM.charge] at tail ⊢
      omega

private def StraightBinding.diagnosticReads (b : StraightBinding) : List ConcreteSpec.Atom :=
  match b.rhs with
  | .scalar (.atom a) => [a.toCore]
  | .scalar (.add l r) => [l.toCore, r.toCore]
  | .move x => [.move x]
  | .construct _ => []

private theorem StraightBinding.diagnosticReads_eq (b : StraightBinding) :
    b.diagnosticReads = b.reads := by
  unfold diagnosticReads StraightBinding.reads
  cases b.rhs with
  | scalar e => cases e <;> rfl
  | move | construct => rfl

private theorem StraightBinding.diagnosticReads_length_le (b : StraightBinding) :
    b.diagnosticReads.length ≤ 2 := by
  unfold diagnosticReads
  cases b.rhs with
  | scalar e => cases e <;> simp
  | move | construct => simp

/-- Walk the reads and spans together, stopping as soon as either ends. -/
private def operandSpanWithWork :
    List ConcreteSpec.Atom → List Surface0.Span → Nat → WorkM (Option Surface0.Span)
  | [], _, _ | _, [], _ => WorkM.bind (WorkM.charge 1) fun _ => pure none
  | _ :: _, span :: _, 0 => WorkM.bind (WorkM.charge 1) fun _ => pure (some span)
  | _ :: reads, _ :: spans, slot + 1 =>
    WorkM.bind (WorkM.charge 1) fun _ => operandSpanWithWork reads spans slot

private theorem operandSpanWithWork_result (reads : List ConcreteSpec.Atom)
    (spans : List Surface0.Span) (slot : Nat) :
    (operandSpanWithWork reads spans slot).result = ((reads.zip spans)[slot]?).map Prod.snd := by
  induction reads generalizing spans slot with
  | nil => cases spans <;> cases slot <;> rfl
  | cons read rest ih =>
    cases spans <;> cases slot <;> simp [operandSpanWithWork, WorkM.bind, Pure.pure, WorkM.pure, ih]

private theorem operandSpanWithWork_bound (reads : List ConcreteSpec.Atom)
    (spans : List Surface0.Span) (slot : Nat) :
    (operandSpanWithWork reads spans slot).cost ≤ reads.length + 1 := by
  induction reads generalizing spans slot with
  | nil => cases spans <;> cases slot <;> exact Nat.le_refl _
  | cons read rest ih =>
    cases spans <;> cases slot <;> simp only [operandSpanWithWork, WorkM.bind, WorkM.charge,
      Pure.pure, WorkM.pure, List.length_cons]
    · omega
    · omega
    · omega
    · rename_i spans slot
      have tail := ih spans slot
      omega

private def StraightProgram.operandAtWithWork (p : StraightProgram)
    (row : Option LocatedStraightBinding) (atEnd : Bool) (slot : Nat) :
    WorkM (Option Surface0.Span) :=
  if atEnd then
    match p.ending with
    | .ret a result => operandSpanWithWork [a.toCore] [result] slot
    | .abort => operandSpanWithWork [] [] slot
  else
    match row with
    | some b => operandSpanWithWork b.statement.diagnosticReads b.operandSpans slot
    | none => operandSpanWithWork [] [] slot

private theorem StraightProgram.operandAtWithWork_result (p : StraightProgram) (position slot : Nat) :
    (p.operandAtWithWork p.bindings[position]? (decide (position = p.bindings.length)) slot).result =
      (p.readsAt position)[slot]?.map Prod.snd := by
  simp only [operandAtWithWork, readsAt, decide_eq_true_eq]
  split
  · cases p.ending <;> simp [operandSpanWithWork_result]
  · cases p.bindings[position]? <;> simp [operandSpanWithWork_result, StraightBinding.diagnosticReads_eq]

private theorem StraightProgram.operandAtWithWork_bound (p : StraightProgram)
    (row : Option LocatedStraightBinding) (atEnd : Bool) (slot : Nat) :
    (p.operandAtWithWork row atEnd slot).cost ≤ 3 := by
  cases atEnd
  · cases row with
    | none =>
      exact Nat.le_trans (operandSpanWithWork_bound [] [] slot) (by decide)
    | some binding =>
      exact Nat.le_trans (operandSpanWithWork_bound _ _ _) (by
        have width := binding.statement.diagnosticReads_length_le
        omega)
  · unfold operandAtWithWork
    cases p.ending with
    | abort => exact Nat.le_trans (operandSpanWithWork_bound [] [] slot) (by decide)
    | ret a result => exact Nat.le_trans (operandSpanWithWork_bound [a.toCore] [result] slot) (by simp)

/-- The span of a written occurrence. -/
def StraightProgram.locate (p : StraightProgram) : WrittenOccurrence → Option Surface0.Span
  | .declaration index => p.declarations[index]?.map Prod.snd
  | .binder position => p.bindings[position]?.map (·.declarationSpan)
  | .operation position =>
    if position = p.bindings.length then some p.endSpan
    else p.bindings[position]?.map (·.operationSpan)
  | .operand position slot => (p.readsAt position)[slot]?.map Prod.snd
  | .constructorName position => p.bindings[position]?.bind (·.constructorSpan)
  | .annotation _ => none
  | .binding x => (p.bindings.find? (fun b => b.statement.destination == some x)).map (·.declarationSpan)

/-- Meter the lookup named by a refusal. The end sentinel removes a
separate length traversal when locating an operation or its operand. -/
def StraightProgram.locateWithWork (p : StraightProgram) :
    WrittenOccurrence → WorkM (Option Surface0.Span)
  | .declaration index =>
    (rowWithWork p.declarations index (pure ())).bind fun (row, _) => pure (row.map Prod.snd)
  | .binder position =>
    (rowWithWork p.bindings position (pure ())).bind fun (row, _) => pure (row.map (·.declarationSpan))
  | .operation position =>
    (rowWithWork p.bindings position (pure ())).bind fun (row, atEnd) =>
      pure (if atEnd then some p.endSpan else row.map (·.operationSpan))
  | .operand position slot =>
    (rowWithWork p.bindings position (pure ())).bind fun (row, atEnd) =>
      (WorkM.charge 2).bind fun _ => p.operandAtWithWork row atEnd slot
  | .constructorName position =>
    (rowWithWork p.bindings position (pure ())).bind fun (row, _) =>
      pure (row.bind (·.constructorSpan))
  | .annotation _ => (WorkM.charge 1).bind fun _ => pure none
  | .binding x => findBindingWithWork x p.bindings (pure ())

theorem StraightProgram.locateWithWork_result (p : StraightProgram) (occurrence : WrittenOccurrence) :
    (p.locateWithWork occurrence).result = p.locate occurrence := by
  cases occurrence <;> simp only [locateWithWork, locate, readsAt, WorkM.bind, WorkM.charge,
    Pure.pure, WorkM.pure, rowWithWork_value, rowWithWork_end, decide_eq_true_eq,
    findBindingWithWork_result, operandAtWithWork_result]

theorem StraightProgram.locateWithWork_work_le (p : StraightProgram) (occurrence : WrittenOccurrence) :
    (p.locateWithWork occurrence).cost ≤ p.declarations.length + p.bindings.length + p.destinationWidths + 6 := by
  cases occurrence with
  | declaration i =>
    have bound := rowWithWork_work p.declarations i (pure ())
    change (rowWithWork p.declarations i (pure ())).cost + 0 ≤ _
    change (rowWithWork p.declarations i (pure ())).cost ≤ 0 + p.declarations.length + 1 at bound
    omega
  | binder pos | operation pos | constructorName pos =>
    have bound := rowWithWork_work p.bindings pos (pure ())
    change (rowWithWork p.bindings pos (pure ())).cost + 0 ≤ _
    change (rowWithWork p.bindings pos (pure ())).cost ≤ 0 + p.bindings.length + 1 at bound
    omega
  | annotation pos => simp [locateWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | binding x =>
    have bound := findBindingWithWork_work_le x p.bindings (pure ())
    simp only [locateWithWork]
    change (findBindingWithWork x p.bindings (pure ())).cost ≤ 0 + p.bindings.length + p.destinationWidths + 1 at bound
    omega
  | operand pos slot =>
    let row := rowWithWork p.bindings pos (pure ())
    have base := rowWithWork_work p.bindings pos (pure ())
    have operand := p.operandAtWithWork_bound row.result.1 row.result.2 slot
    change row.cost + (2 + (p.operandAtWithWork row.result.1 row.result.2 slot).cost) ≤ _
    change row.cost ≤ 0 + p.bindings.length + 1 at base
    omega

/-- The occurrence a locus names at a body position. -/
def occurrenceAt (position : Nat) : Admission.Locus → WrittenOccurrence
  | .operation => .operation position
  | .binder => .binder position
  | .operand slot => .operand position slot
  | .constructorName => .constructorName position
  | .annotation => .annotation position

/-- The occurrence a refusal's primary span is selected from: the locus its failing obligation
names, at its position, or a declaration refusal's declaration name. A projection: no search. -/
def primaryOccurrence : Admission.Refusal → WrittenOccurrence
  | .atPosition position locus _ => occurrenceAt position locus
  | .duplicateStructName index _ | .reservedStructName index _ | .duplicateDeclaredField index _ _ =>
    .declaration index

/-- The labelled occurrences a refusal's related spans are selected from: an unused or undischarged
local is related to its binder. -/
def relatedOccurrences : Admission.Refusal → List (Name × WrittenOccurrence)
  | .atPosition _ _ (.unusedBinding x) | .atPosition _ _ (.liveLinearBinding x) => [(⟨"binding"⟩, .binding x)]
  | _ => []

/-- A Slice 0 view reads each binding's operands at their written spans, and the result at the
result span. -/
theorem AdmissionView.zero_readsAt (p : EarlyProgram) (position : Nat) :
    (AdmissionView.zero p).located.readsAt position =
      if position = p.bindings.length then [(p.ret.toCore, p.resultSpan)]
      else (p.bindings[position]?.map LocatedBinding.readSpans).getD [] := by
  simp only [StraightProgram.readsAt, AdmissionView.located, List.length_map, List.getElem?_map]
  split
  · rfl
  · cases p.bindings[position]? with
    | none => rfl
    | some b =>
      rcases b with ⟨⟨_, e⟩, _, _, _, _⟩
      cases e <;> rfl

private def locatedBindingOperandSpans : LocatedBinding → List Surface0.Span
  | ⟨⟨_, .atom _⟩, span, _, _, _⟩ => [span]
  | ⟨⟨_, .add ..⟩, _, _, (left, right), _⟩ => [left, right]

private theorem locatedBindingOperandSpans_eq (b : LocatedBinding) :
    locatedBindingOperandSpans b = b.readSpans.map Prod.snd := by
  rcases b with ⟨⟨_, expr⟩, _, _, _, _⟩
  cases expr <;> rfl

private def locatedRowsWithWork :
    List LocatedBinding → List LocatedStraightBinding → Nat → WorkM (List LocatedStraightBinding)
  | [], acc, work => WorkM.bind (WorkM.charge work) fun _ => WorkM.reverse acc
  | b :: rest, acc, work =>
    let row : LocatedStraightBinding := ⟨.slice0 b.statement, b.operationSpan, b.declarationSpan,
      locatedBindingOperandSpans b, b.name, none⟩
    locatedRowsWithWork rest (row :: acc) (work + 4)

private theorem locatedRows_result (bindings : List LocatedBinding) (acc : List LocatedStraightBinding)
    (work : Nat) :
    (locatedRowsWithWork bindings acc work).result = acc.reverse ++ bindings.map (fun b =>
      ⟨.slice0 b.statement, b.operationSpan, b.declarationSpan, b.readSpans.map Prod.snd, b.name, none⟩) := by
  induction bindings generalizing acc work with
  | nil => simp [locatedRowsWithWork, WorkM.bind]
  | cons row rest ih =>
    simp [locatedRowsWithWork, ih, locatedBindingOperandSpans_eq, List.reverse_cons, List.append_assoc]

private theorem locatedRows_work (bindings : List LocatedBinding) (acc : List LocatedStraightBinding)
    (work : Nat) :
    (locatedRowsWithWork bindings acc work).cost = work + acc.length + 5 * bindings.length := by
  induction bindings generalizing acc work with
  | nil => simp [locatedRowsWithWork, WorkM.bind, WorkM.charge]
  | cons row rest ih =>
    simp only [locatedRowsWithWork, ih, List.length_cons]
    omega

/-- Locate a view once. Slice 0 charges for row visits, its at most two
operand spans per row, emission, and the reversal. Slice 1 already has the
located representation. -/
def AdmissionView.locatedWithWork : AdmissionView → WorkM StraightProgram
  | .one p => pure p
  | .zero p =>
    WorkM.bind (locatedRowsWithWork p.bindings [] 0) fun bindings =>
      pure ⟨[], bindings, .ret p.ret p.resultSpan, p.returnSpan⟩

theorem AdmissionView.locatedWithWork_result (v : AdmissionView) :
    v.locatedWithWork.result = v.located := by
  cases v <;> simp [locatedWithWork, located, locatedRows_result, WorkM.bind, Pure.pure, WorkM.pure]

theorem AdmissionView.locatedWithWork_work_le (v : AdmissionView) :
    v.locatedWithWork.cost ≤ 5 * v.located.bindings.length := by
  cases v <;> simp [locatedWithWork, located, locatedRows_work, WorkM.bind, Pure.pure, WorkM.pure]

private def relatedWithWork (p : StraightProgram) :
    List (Name × WrittenOccurrence) → WorkM (Option (List (Name × FileSpan)))
  | [] => pure (some [])
  | (label, occurrence) :: rest =>
    WorkM.bind (p.locateWithWork occurrence) fun located =>
      WorkM.bind (WorkM.charge 1) fun _ =>
        match located with
        | none => pure none
        | some span =>
          WorkM.bind (relatedWithWork p rest) fun tail =>
            pure (tail.map ((label, surfaceFileSpan span) :: ·))

private theorem relatedWithWork_result (p : StraightProgram) (items : List (Name × WrittenOccurrence)) :
    (relatedWithWork p items).result = items.mapM (fun (label, occurrence) =>
      (p.locate occurrence).map (fun span => (label, surfaceFileSpan span))) := by
  induction items with
  | nil => rfl
  | cons item rest ih =>
    obtain ⟨label, occurrence⟩ := item
    simp only [relatedWithWork, WorkM.bind, WorkM.charge,
      StraightProgram.locateWithWork_result, List.mapM_cons]
    cases p.locate occurrence
    · rfl
    · rw [← ih]
      cases (relatedWithWork p rest).result <;> rfl

private theorem relatedWithWork_work_le (p : StraightProgram) (items : List (Name × WrittenOccurrence)) :
    (relatedWithWork p items).cost ≤ items.length * (p.declarations.length + p.bindings.length + p.destinationWidths + 7) := by
  induction items with
  | nil => simp [relatedWithWork, Pure.pure, WorkM.pure]
  | cons item rest ih =>
    obtain ⟨label, occurrence⟩ := item
    have bound := p.locateWithWork_work_le occurrence
    simp only [relatedWithWork, WorkM.bind, WorkM.charge,
      Pure.pure, WorkM.pure, List.length_cons, Nat.add_mul, Nat.one_mul]
    split <;> dsimp only <;> omega

private theorem relatedOccurrences_length (r : Admission.Refusal) :
    (relatedOccurrences r).length ≤ 1 := by
  cases r
  case atPosition _ _ reason => cases reason <;> simp [relatedOccurrences]
  all_goals simp [relatedOccurrences]

/-- Raw straight-line Core crosses the boundary by explicitly paying to pack
every numeric occurrence. The slice tag is retained for structural validation. -/
def CoreInput.packRawWithWork {language : CoreLanguage} (project : Project) (slice : Slice)
    (view : AdmissionView) (compatible : language = sliceLanguage view.slice) : WorkM (CoreInput language) :=
  view.locatedWithWork.attach.bind fun ⟨located, projected⟩ =>
    located.packRawWithWork.bind fun packed =>
      have same : view.located = located := view.locatedWithWork_result.symm.trans projected
      pure ⟨project, slice, .straightLine view compatible, (same.symm ▸ packed : PackedBody view.located)⟩

theorem CoreInput.packRawWithWork_cost {language : CoreLanguage} (project : Project) (slice : Slice)
    (view : AdmissionView) (compatible : language = sliceLanguage view.slice) :
    (CoreInput.packRawWithWork project slice view compatible).cost =
      view.locatedWithWork.cost + view.located.rawPackingCost := by
  change view.locatedWithWork.cost + (view.locatedWithWork.result.packRawWithWork.cost + 0) = _
  rw [StraightProgram.packRawWithWork_cost, view.locatedWithWork_result, Nat.add_zero]


/-- Render the primary and related occurrences from the same located view. -/
def AdmissionView.renderWithWork (v : AdmissionView) (r : Admission.Refusal) :
    WorkM (Option RefusalCause) :=
  WorkM.bind v.locatedWithWork fun p =>
    WorkM.bind (p.locateWithWork (primaryOccurrence r)) fun primary =>
      WorkM.bind (WorkM.charge 1) fun _ =>
        match primary with
        | none => pure none
        | some span =>
          WorkM.bind (relatedWithWork p (relatedOccurrences r)) fun related =>
            pure (related.map (fun rows => .core v.context (surfaceFileSpan span) rows r))

def AdmissionView.render (v : AdmissionView) (r : Admission.Refusal) : Option RefusalCause :=
  (v.renderWithWork r).result

theorem AdmissionView.render_eq (v : AdmissionView) (r : Admission.Refusal) :
    v.render r = (do
      let primary ← v.located.locate (primaryOccurrence r)
      let related ← (relatedOccurrences r).mapM fun (label, occurrence) =>
        (v.located.locate occurrence).map fun span => (label, surfaceFileSpan span)
      return .core v.context (surfaceFileSpan primary) related r) := by
  simp only [render, renderWithWork, WorkM.bind, WorkM.charge,
    locatedWithWork_result, StraightProgram.locateWithWork_result,
    relatedWithWork_result, Bind.bind, Option.bind]
  cases v.located.locate (primaryOccurrence r) with
  | none => rfl
  | some span =>
    cases (List.mapM (fun (label, occurrence) =>
      (v.located.locate occurrence).map (fun span => (label, surfaceFileSpan span))) (relatedOccurrences r)) <;> rfl

theorem AdmissionView.render_work_le (v : AdmissionView) (r : Admission.Refusal) :
    (v.renderWithWork r).cost ≤
      2 * v.located.declarations.length + 7 * v.located.bindings.length +
        2 * v.located.destinationWidths + 14 := by
  have convert := v.locatedWithWork_work_le
  have locate := v.located.locateWithWork_work_le (primaryOccurrence r)
  have related := relatedWithWork_work_le v.located (relatedOccurrences r)
  have sub := Nat.mul_le_mul_right (v.located.declarations.length + v.located.bindings.length + v.located.destinationWidths + 7)
    (relatedOccurrences_length r)
  rw [Nat.one_mul] at sub
  simp only [renderWithWork, WorkM.bind, WorkM.charge,
    Pure.pure, WorkM.pure, locatedWithWork_result]
  split <;> dsimp only <;> omega

/-- A payload has the primary span selected by the fault and the spans of all selected related
occurrences, in label order. The Core context and refusal identify the cited rule. -/
def AdmissionView.RefusalAt (v : AdmissionView) (r : Admission.Refusal) (cause : RefusalCause) : Prop :=
  ∃ primary related, v.located.locate (primaryOccurrence r) = some primary ∧
    (relatedOccurrences r).mapM (fun (label, occurrence) =>
      (v.located.locate occurrence).map fun span => (label, surfaceFileSpan span)) = some related ∧
    cause = .core v.context (surfaceFileSpan primary) related r

theorem AdmissionView.render_eq_some_iff (v : AdmissionView) (r : Admission.Refusal)
    (cause : RefusalCause) : v.render r = some cause ↔ v.RefusalAt r cause := by
  simp [render_eq, RefusalAt, Bind.bind, Option.bind_eq_some_iff, Pure.pure, eq_comm (a := cause)]

def atomLiterals (a : Slice0.Atom) (span : Surface0.Span) : List (Nat × Surface0.Span) :=
  match a with
  | .lit n => [(n, span)]
  | .var _ => []

def LocatedBinding.literals : LocatedBinding → List (Nat × Surface0.Span)
  | ⟨⟨_, .atom a⟩, span, _, _, _⟩ => atomLiterals a span
  | ⟨⟨_, .add l r⟩, _, _, (ls, rs), _⟩ => atomLiterals l ls ++ atomLiterals r rs

def EarlyProgram.literals (p : EarlyProgram) : List (Nat × Surface0.Span) :=
  p.bindings.flatMap LocatedBinding.literals ++ atomLiterals p.ret p.resultSpan

namespace SurfacePreparation
open ConcreteSpec.Surface0

/-- Select the subsequent Core entry. Under stage-order refusal precedence
(docs/decisions.md#decided-2026-11-28-refusal-precedence), both entries share the
identical left-to-right surface preparation pass; Core checking runs only after
surface preparation succeeds. -/
inductive Purpose where
  | eligibility | admission
  deriving DecidableEq

structure State where
  private next : Nat := 0
  private bindings : List LocatedBinding := []

abbrev Scope := List (String × ConcreteSpec.Var)

structure LocatedAtom where
  atom : Slice0.Atom
  span : Surface0.Span

inductive Rhs where
  | atom (value : LocatedAtom)
  | add (lhs rhs : LocatedAtom) (site : Surface0.Span)

private def Rhs.bind (rhs : Rhs) (s : State)
    (decl : Option Surface0.Span := none) (name : ConstructName := .unnamed none) : (Var × Surface0.Span) × State :=
  let x : Var := ⟨s.next⟩
  let b : LocatedBinding := match rhs with
    | .atom a => ⟨⟨x, .atom a.atom⟩, a.span, decl.getD a.span, (), name⟩
    | .add l r site => ⟨⟨x, .add l.atom r.atom⟩, site, decl.getD site, (l.span, r.span), name⟩
  ((x, b.operationSpan), {s with next := s.next + 1, bindings := b :: s.bindings})

private theorem Rhs.bind_fresh (rhs : Rhs) (s : State) (decl : Option Surface0.Span) (name : ConstructName)
    (x : Var) (below : x.id < s.next) : (rhs.bind s decl name).1.1 ≠ x := by
  intro same
  exact (Nat.ne_of_lt below) (congrArg Var.id same).symm

private def Rhs.asAtom (rhs : Rhs) (s : State) : LocatedAtom × State :=
  match rhs with
  | .atom a => (a, s)
  | .add .. =>
    let ((x, site), s) := rhs.bind s
    (⟨.var x, site⟩, s)

private def expr (scope : Scope) (s : State) : Surface0.Expr → Except RefusalCause (Rhs × State)
  | .integer n suffix span =>
    letI : Decidable (Slice0Rules.ExpectedTypeLiteral suffix) := inferInstanceAs (Decidable (suffix = none))
    if ¬ Slice0Rules.ExpectedTypeLiteral suffix then throw (.surface (.integerSuffix span))
    else .ok (.atom ⟨.lit n, span⟩, s)

  | .local name span =>
    match scope.lookup name with
    | some x => .ok (.atom ⟨.var x, span⟩, s)
    | none => throw (.surface (.unknownLocal name span))

  | .add left right site => do
    let (lhs, s) ← expr scope s left
    -- Materialize `lhs` before lowering a compound `right` so A-normalization
    -- preserves left-to-right evaluation and Core checking order.
    let (a, s) := match right with
      | .add .. =>
        let ((x, span), s) := lhs.bind s
        (⟨.var x, span⟩, s)
      | .integer .. | .local .. => lhs.asAtom s
    let (rhs, s) ← expr scope s right
    let (b, s) := rhs.asAtom s
    return (.add a b site, s)

private def body (scope : Scope) (s : State) (closeBrace : Surface0.Span) :
    List Statement → Except RefusalCause EarlyProgram
  | [] => throw (.surface (.fallthrough closeBrace))
  | .bind binding _ :: rest => do
    letI : Decidable (Slice0Rules.NamedBinding binding.name) := inferInstanceAs (Decidable (binding.name ≠ "_"))
    unless Slice0Rules.NamedBinding binding.name do throw (.surface (.wildcard binding.span))
    if binding.name ∈ scope.map Prod.fst then throw (.surface (.duplicateBinder binding.name binding.span))
    letI : Decidable (Slice0Rules.UnreservedLocal binding.name) := inferInstanceAs (Decidable (UnreservedLocalName binding.name))
    unless Slice0Rules.UnreservedLocal binding.name do throw (.surface (.reservedBinder binding.name binding.span))
    let (rhs, s) ← expr scope s binding.rhs
    let ((x, _), s) := rhs.bind s (some binding.span) (.named ⟨binding.name⟩)
    body ((binding.name, x) :: scope) s closeBrace rest

  | .ret value span :: rest => do
    let (rhs, s) ← expr scope s value
    let (ret, s) := rhs.asAtom s
    if let next :: _ := rest then
      throw (.surface (.unreachable next.span))
    return ⟨s.bindings.reverse, ret.atom, span, ret.span⟩

/-- Check Slice 0 surface rules strictly left-to-right: entry name first, then
each binding and return RHS in source order, immediate unreachable refusal after
a return, and fallthrough at the closing brace. Core checking runs only after
surface preparation succeeds. -/
def prepareSurface0Reference (ast : Surface0.Program) (_purpose : Purpose := .admission) :
    Except RefusalCause EarlyProgram := do
  letI : Decidable (Slice0Rules.EntryName ast.name) := inferInstanceAs (Decidable (ast.name = "main"))
  unless Slice0Rules.EntryName ast.name do throw (.surface (.unexpectedEntry ast.nameSpan))
  body [] {} ast.closeBrace ast.body

/-! ### Slice 1 preparation

`prepareSurface1` resolves names in one left-to-right traversal of the located Slice 1 AST and
emits the canonical straight-line fragment. Within a binding it checks the binder, then the
annotation, then the right-hand side, in written order. It keeps `Surface1.StructDeclared` for
annotations and destructure patterns; expression typing, read modes, ownership, literal range and
arithmetic evidence are left to Core. -/

/-- The emitted bindings (reversed), their count, and the next fresh variable. -/
structure State1 where
  next : Nat := 0
  bindings : List LocatedStraightBinding := []
  emitted : { n : Nat // n = bindings.length } := ⟨bindings.length, rfl⟩

theorem State1.emitted_eq (s : State1) : s.emitted.val = s.bindings.length :=
  s.emitted.property

/-- A lowered Slice 1 operand: a scalar right-hand side, a move or an empty constructor, each with
the span of the written operation. A constructor also keeps the span of its written struct name. -/
inductive Rhs1 where
  | scalar (rhs : Rhs)
  | move (x : Var) (span : Surface0.Span)
  | construct (name : Name) (nameSpan span : Surface0.Span)

def Rhs1.expr : Rhs1 → StraightExpr
  | .scalar (.atom a) => .scalar (.atom a.atom)
  | .scalar (.add l r _) => .scalar (.add l.atom r.atom)
  | .move x _ => .move x
  | .construct name _ _ => .construct name

/-- The operand slots of a lowered operand, one per Core read in read order: an atom's own span,
both operands of an addition, or the moved name. A constructor reads nothing. -/
def Rhs1.operands : Rhs1 → List Surface0.Span
  | .scalar (.atom a) => [a.span]
  | .scalar (.add l r _) => [l.span, r.span]
  | .move _ span => [span]
  | .construct .. => []

/-- A lowered operand has one operand slot per Core read of any binding of it. -/
theorem Rhs1.operands_bind (rhs : Rhs1) (binder : ConcreteSpec.Binder) (ty : StraightType) :
    rhs.operands.length = (StraightBinding.bind binder ty rhs.expr).reads.length := by
  rcases rhs with (⟨_⟩ | ⟨_, _, _⟩) | _ | _ <;> rfl

theorem Rhs1.operands_destructure (rhs : Rhs1) (name : Name) :
    rhs.operands.length = (StraightBinding.destructure name rhs.expr).reads.length := by
  rcases rhs with (⟨_⟩ | ⟨_, _, _⟩) | _ | _ <;> rfl

/-- The written operation: an atom's own span, an addition's operator, the moved name, or a
constructor's extent. -/
def Rhs1.span : Rhs1 → Surface0.Span
  | .scalar (.atom a) => a.span
  | .scalar (.add _ _ site) => site
  | .move _ span | .construct _ _ span => span

/-- The written struct name of a constructor operand. -/
def Rhs1.constructorSpan : Rhs1 → Option Surface0.Span
  | .construct _ nameSpan _ => some nameSpan
  | _ => none

def State1.emit (s : State1) (statement : StraightBinding) (operation declaration : Surface0.Span)
    (operands : List Surface0.Span) (name : ConstructName) (constructor : Option Surface0.Span) : State1 :=
  { s with
    bindings := ⟨statement, operation, declaration, operands, name, constructor⟩ :: s.bindings
    emitted := ⟨s.emitted.val + 1, congrArg (· + 1) s.emitted_eq⟩ }

def State1.fresh (s : State1) : Var × State1 :=
  (⟨s.next⟩, { s with next := s.next + 1 })

/-- Materialize an operand as a `u8` temporary at the operand's written operation. -/
def Rhs1.bindTemp (rhs : Rhs1) (s : State1) : LocatedAtom × State1 :=
  let (x, s) := s.fresh
  (⟨.var x, rhs.span⟩, s.emit (.bind (.name x) .u8 rhs.expr) rhs.span rhs.span rhs.operands (.unnamed none) rhs.constructorSpan)

/-- A scalar atom is read in place; every other operand is materialized first. -/
def Rhs1.asAtom (rhs : Rhs1) (s : State1) : LocatedAtom × State1 :=
  match rhs with
  | .scalar (.atom a) => (a, s)
  | _ => rhs.bindTemp s

/-- Lower one expression and retain the work even when a read or suffix check
refuses. Each node visit costs one tick. An addition reserves two more ticks
for materializing its operands. -/
private def expr1Work (resolve : String → WorkM (Option Var)) (s : State1) :
    Surface1.Expr → WorkM (Except RefusalCause (Rhs1 × State1))
  | .integer n suffix span =>
    WorkM.bind (WorkM.charge 1) fun _ =>
      letI : Decidable (Slice0Rules.ExpectedTypeLiteral suffix) := inferInstanceAs (Decidable (suffix = none))
      pure (if ¬ Slice0Rules.ExpectedTypeLiteral suffix then .error (.surface (.integerSuffix span))
        else .ok (.scalar (.atom ⟨.lit n, span⟩), s))
  | .local name span =>
    WorkM.bind (resolve name) fun value =>
      WorkM.bind (WorkM.charge 1) fun _ =>
        pure (match value with
          | some x => .ok (.scalar (.atom ⟨.var x, span⟩), s)
          | none => .error (.surface (.unknownLocal name span)))
  | .move name _ nameSpan =>
    WorkM.bind (resolve name) fun value =>
      WorkM.bind (WorkM.charge 1) fun _ =>
        pure (match value with
          | some x => .ok (.move x nameSpan, s)
          | none => .error (.surface (.unknownLocal name nameSpan)))
  | .construct name nameSpan extent =>
    WorkM.bind (WorkM.charge 1) fun _ => pure (.ok (.construct ⟨name⟩ nameSpan extent, s))
  | .add left right site =>
    WorkM.bind (WorkM.charge 1) fun _ =>
      WorkM.bind (expr1Work resolve s left) fun lowerLeft =>
        match lowerLeft with
        | .error err => pure (.error err)
        | .ok (lhs, s) =>
          let (a, s) := if right.materialized then lhs.bindTemp s else lhs.asAtom s
          WorkM.bind (WorkM.charge 1) fun _ =>
            WorkM.bind (expr1Work resolve s right) fun lowerRight =>
              match lowerRight with
              | .error err => pure (.error err)
              | .ok (rhs, s) =>
                let (b, s) := rhs.asAtom s
                WorkM.bind (WorkM.charge 1) fun _ => pure (.ok (.scalar (.add a b site), s))

/-- Expose the components of expression preparation for the existing
result and cost proofs. The executable body uses the WorkM producer. -/
def expr1WithWork (resolve : String → WorkM (Option Var)) (s : State1) (expr : Surface1.Expr) :
    Except RefusalCause (Rhs1 × State1) × Nat :=
  let run := expr1Work resolve s expr
  (run.result, run.cost)

private theorem expr1WithWork_eq (resolve : String → WorkM (Option Var)) (s : State1)
    (expr : Surface1.Expr) : expr1WithWork resolve s expr = match expr with
  | .integer n suffix span =>
    letI : Decidable (Slice0Rules.ExpectedTypeLiteral suffix) := inferInstanceAs (Decidable (suffix = none))
    (if ¬ Slice0Rules.ExpectedTypeLiteral suffix then .error (.surface (.integerSuffix span))
     else .ok (.scalar (.atom ⟨.lit n, span⟩), s), 1)
  | .local name span =>
    let value := (resolve name).result
    let work := (resolve name).cost
    (match value with
     | some x => .ok (.scalar (.atom ⟨.var x, span⟩), s)
     | none => .error (.surface (.unknownLocal name span)), work + 1)
  | .move name _ nameSpan =>
    let value := (resolve name).result
    let work := (resolve name).cost
    (match value with
     | some x => .ok (.move x nameSpan, s)
     | none => .error (.surface (.unknownLocal name nameSpan)), work + 1)
  | .construct name nameSpan extent => (.ok (.construct ⟨name⟩ nameSpan extent, s), 1)
  | .add left right site =>
    match expr1WithWork resolve s left with
    | (.error err, work) => (.error err, work + 1)
    | (.ok (lhs, s), leftWork) =>
      let (a, s) := if right.materialized then lhs.bindTemp s else lhs.asAtom s
      match expr1WithWork resolve s right with
      | (.error err, rightWork) => (.error err, leftWork + rightWork + 2)
      | (.ok (rhs, s), rightWork) =>
        let (b, s) := rhs.asAtom s
        (.ok (.scalar (.add a b site), s), leftWork + rightWork + 3) := by
  cases expr with
  | integer | «local» | move | construct =>
    simp only [expr1WithWork, expr1Work, WorkM.bind, WorkM.charge, Pure.pure,
      WorkM.pure, Nat.add_zero] <;> rfl
  | add left right site =>
    dsimp only [expr1WithWork, expr1Work, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
    generalize (expr1Work resolve s left).result = lowered
    cases lowered with
    | error =>
      apply Prod.ext
      · rfl
      · change 1 + ((expr1Work resolve s left).cost + 0) = (expr1Work resolve s left).cost + 1
        omega
    | ok pair =>
      obtain ⟨lhs, next⟩ := pair
      dsimp only
      generalize (if right.materialized then lhs.bindTemp next else lhs.asAtom next) = placed
      obtain ⟨atom, after⟩ := placed
      dsimp only
      generalize (expr1Work resolve after right).result = lowered
      cases lowered with
      | error =>
        apply Prod.ext
        · rfl
        · change 1 + ((expr1Work resolve s left).cost + (1 + ((expr1Work resolve after right).cost + 0))) =
            (expr1Work resolve s left).cost + (expr1Work resolve after right).cost + 2
          omega
      | ok pair =>
        obtain ⟨rhs, final⟩ := pair
        apply Prod.ext
        · rfl
        · change 1 + ((expr1Work resolve s left).cost + (1 + ((expr1Work resolve after right).cost + (1 + 0)))) =
            (expr1Work resolve s left).cost + (expr1Work resolve after right).cost + 3
          omega

private theorem expr1WithWork_add (resolve : String → WorkM (Option Var)) (s : State1)
    (left right : Surface1.Expr) (site : Surface0.Span) :
    expr1WithWork resolve s (.add left right site) =
    match expr1WithWork resolve s left with
    | (.error err, work) => (.error err, work + 1)
    | (.ok (lhs, s), leftWork) =>
      let (a, s) := if right.materialized then lhs.bindTemp s else lhs.asAtom s
      match expr1WithWork resolve s right with
      | (.error err, rightWork) => (.error err, leftWork + rightWork + 2)
      | (.ok (rhs, s), rightWork) =>
        let (b, s) := rhs.asAtom s
        (.ok (.scalar (.add a b site), s), leftWork + rightWork + 3) :=
  expr1WithWork_eq _ _ _

private theorem expr1WithWork_resultProjection (resolve : String → WorkM (Option Var))
    (s : State1) (expr : Surface1.Expr) :
    (expr1WithWork resolve s expr).1 = (expr1Work resolve s expr).result := rfl

private theorem expr1WithWork_costProjection (resolve : String → WorkM (Option Var))
    (s : State1) (expr : Surface1.Expr) :
    (expr1WithWork resolve s expr).2 = (expr1Work resolve s expr).cost := rfl

def expr1Using (resolve : String → WorkM (Option Var)) (s : State1) (expr : Surface1.Expr) :
    Except RefusalCause (Rhs1 × State1) :=
  (expr1WithWork resolve s expr).1

def expr1 (scope : Scope) :=
  expr1Using (fun name => pure (scope.lookup name))

theorem expr1Using_list (scope : Scope) (s : State1) (expr : Surface1.Expr) :
    expr1Using (fun name => pure (scope.lookup name)) s expr = expr1 scope s expr := rfl

theorem expr1Using_congr {r₁ r₂ : String → WorkM (Option Var)}
    (same : ∀ n, (r₁ n).result = (r₂ n).result) (expr : Surface1.Expr) (s : State1) :
    expr1Using r₁ s expr = expr1Using r₂ s expr := by
  induction expr generalizing s with
  | integer | construct => rfl
  | «local» name span => simp only [expr1Using, expr1WithWork_eq, same]
  | move name token span => simp only [expr1Using, expr1WithWork_eq, same]
  | add left right site ihL ihR =>
    have eqL := ihL s
    simp only [expr1Using, expr1WithWork_add]
    cases left₁ : expr1WithWork r₁ s left with
    | mk result₁ ticks₁ =>
      cases left₂ : expr1WithWork r₂ s left with
      | mk result₂ ticks₂ =>
        simp only [expr1Using, left₁, left₂] at eqL
        subst result₂
        cases result₁ with
        | error => rfl
        | ok pair =>
          obtain ⟨lhs, next⟩ := pair
          let materialized := (if right.materialized then lhs.bindTemp next else lhs.asAtom next).2
          have eqR := ihR materialized
          dsimp only
          generalize h₁ : expr1WithWork r₁ materialized right = result₁
          generalize h₂ : expr1WithWork r₂ materialized right = result₂
          cases result₁ with
          | mk value₁ work₁ =>
            cases result₂ with
            | mk value₂ work₂ =>
              simp only [expr1Using, h₁, h₂] at eqR
              subst value₂
              cases value₁ <;> rfl

/-- A bound in terms of expression visits, materialization slots and the
UTF-8 lengths of local reads. -/
def expr1Budget : Surface1.Expr → Nat
  | .local name _ | .move name .. => 33 * name.utf8ByteSize + 2
  | .add left right _ => expr1Budget left + expr1Budget right + 3
  | _ => 1

theorem expr1_work_le (resolve : String → WorkM (Option Var))
    (lookupBound : ∀ n, (resolve n).cost ≤ 33 * n.utf8ByteSize + 1)
    (expr : Surface1.Expr) (s : State1) :
    (expr1WithWork resolve s expr).2 ≤ expr1Budget expr := by
  induction expr generalizing s with
  | integer | construct => exact Nat.le_refl _
  | «local» name span | move name _ span =>
    simp only [expr1WithWork_eq, expr1Budget]
    exact Nat.add_le_add_right (lookupBound name) 1
  | add left right site ihL ihR =>
    have leftBound := ihL s
    simp only [expr1WithWork_add, expr1Budget]
    cases hL : expr1WithWork resolve s left with
    | mk result leftWork =>
      simp only [hL] at leftBound
      cases result with
      | error =>
        change leftWork + 1 ≤ _
        omega
      | ok pair =>
        obtain ⟨lhs, next⟩ := pair
        let next := (if right.materialized then lhs.bindTemp next else lhs.asAtom next).2
        have rightBound := ihR next
        cases hR : expr1WithWork resolve next right with
        | mk result rightWork =>
          simp only [hR] at rightBound
          cases result <;> simp only [next] at hR <;> simp only [hR] <;> omega

private theorem Rhs1.asAtom_emitted_le (rhs : Rhs1) (s : State1) :
    (rhs.asAtom s).2.emitted.val ≤ s.emitted.val + 1 := by
  cases rhs with
  | scalar rhs => cases rhs <;> simp [Rhs1.asAtom, Rhs1.bindTemp, State1.fresh, State1.emit]
  | move | construct => exact Nat.le_refl _

private theorem expr1_emitted_le (resolve : String → WorkM (Option Var))
    (expr : Surface1.Expr) (s : State1) {rhs : Rhs1} {next : State1}
    (run : (expr1WithWork resolve s expr).1 = .ok (rhs, next)) :
    next.emitted.val ≤ s.emitted.val + (expr1WithWork resolve s expr).2 := by
  induction expr generalizing s rhs next with
  | integer n suffix span =>
    simp only [expr1WithWork_eq] at run ⊢
    split at run <;> cases run
    omega
  | «local» name span | move name _ span =>
    simp only [expr1WithWork_eq] at run ⊢
    split at run <;> cases run
    omega
  | construct =>
    cases run
    omega
  | add left right span ihL ihR =>
    simp only [expr1WithWork_add] at run ⊢
    split at run
    · contradiction
    · rename_i lhs first leftWork hL
      let a := if right.materialized then lhs.bindTemp first else lhs.asAtom first
      have l := ihL s (congrArg Prod.fst hL)
      rw [hL] at l
      have la : a.2.emitted.val ≤ first.emitted.val + 1 := by
        by_cases h : right.materialized = true
        · dsimp only [a]
          rw [ite_eq_left h]
          exact Nat.le_refl _
        · dsimp only [a]
          rw [ite_eq_right h]
          exact lhs.asAtom_emitted_le first
      split at run
      · contradiction
      · rename_i rhs' after rightWork hR
        have r := ihR a.2 (congrArg Prod.fst hR)
        change _ ≤ a.2.emitted.val + (expr1WithWork resolve a.2 right).2 at r
        rw [hR] at r
        have rb := rhs'.asAtom_emitted_le after
        cases run
        change (rhs'.asAtom after).2.emitted.val ≤ s.emitted.val + (leftWork + rightWork + 3)
        omega

theorem expr1_equation (scope : Scope) (s : State1) (expr : Surface1.Expr) :
    expr1 scope s expr = (match expr with
  | .integer n suffix span =>
    letI : Decidable (Slice0Rules.ExpectedTypeLiteral suffix) := inferInstanceAs (Decidable (suffix = none))
    if ¬ Slice0Rules.ExpectedTypeLiteral suffix then throw (.surface (.integerSuffix span))
    else .ok (.scalar (.atom ⟨.lit n, span⟩), s)
  | .local name span =>
    match scope.lookup name with
    | some x => .ok (.scalar (.atom ⟨.var x, span⟩), s)
    | none => throw (.surface (.unknownLocal name span))
  | .move name _ nameSpan =>
    match scope.lookup name with
    | some x => .ok (.move x nameSpan, s)
    | none => throw (.surface (.unknownLocal name nameSpan))
  | .construct name nameSpan extent => .ok (.construct ⟨name⟩ nameSpan extent, s)
  | .add left right site => do
    let (lhs, s) ← expr1 scope s left
    let (a, s) := if right.materialized then lhs.bindTemp s else lhs.asAtom s
    let (rhs, s) ← expr1 scope s right
    let (b, s) := rhs.asAtom s
    return (.scalar (.add a b site), s)) := by
  cases expr with
  | add left right site =>
    simp only [expr1, expr1Using, expr1WithWork_add, Bind.bind, Except.bind]
    split <;> rename_i eq
    · rw [eq]
    · rename_i lhs newState work _
      split <;> rename_i eqR
      · simp only [eq, eqR]
      · simp only [eq, eqR]; rfl
  | _ => rfl

/-- Find the first terminator kind for preparation diagnostics. Charge one tick
for inspecting a list cell and five ticks for comparing a call with the fixed
UTF-8 spelling `abort`. The empty-list branch also costs one tick. -/
private def bodyContextFrom : List Surface1.Statement → Nat → WorkM CoreContext
  | [], work | .ret .. :: _, work =>
    WorkM.bind (WorkM.charge (work + 1)) fun _ => pure .returning
  | .call name .. :: rest, work =>
    if name = "abort" then
      WorkM.bind (WorkM.charge (work + 6)) fun _ => pure .aborting
    else bodyContextFrom rest (work + 6)
  | .bind .. :: rest, work => bodyContextFrom rest (work + 1)

def bodyContextWithWork (body : List Surface1.Statement) : WorkM CoreContext :=
  bodyContextFrom body 0

def bodyContext (body : List Surface1.Statement) : CoreContext :=
  (bodyContextWithWork body).finish

private theorem bodyContextFrom_work_le (body : List Surface1.Statement) (work : Nat) :
    (bodyContextFrom body work).cost ≤ work + 6 * body.length + 1 := by
  induction body generalizing work with
  | nil => exact Nat.le_refl _
  | cons statement rest ih =>
    cases statement <;> simp only [bodyContextFrom, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure,
      List.length_cons]
    · have tail := ih (work + 1)
      omega
    · omega
    · split
      · change work + 6 ≤ _
        omega
      · have tail := ih (work + 6)
        omega

/-- The diagnostic pre-scan is bounded even when preparation subsequently
refuses before reaching the body. -/
theorem bodyContext_work_le (body : List Surface1.Statement) :
    (bodyContextWithWork body).cost ≤ 6 * body.length + 1 := by
  simpa [bodyContextWithWork] using bodyContextFrom_work_le body 0

/-- `Surface1.StructDeclared` refused at the written name, at the Core position of the
statement being prepared: an annotation's name (`annotation`) or a destructure's struct name
(`binder`, as Core's destructure check names it). -/
def structUndeclared (context : CoreContext) (position : Nat) (locus : Admission.Locus) (name : String)
    (span : Surface0.Span) : RefusalCause :=
  .core context (surfaceFileSpan span) [] (.atPosition position locus (.unknownStruct ⟨name⟩))

/-- A written annotation: `u8`, or a declared struct. -/
def annotationUsing (declared : String → Bool) (context : CoreContext) (position : Nat)
    (span : Surface0.Span) : Ty → Except RefusalCause StraightType
  | .scalar (.int .u8) => .ok .u8
  | .struct name =>
    if declared name.text then .ok (.nominal name)
    else .error (structUndeclared context position .annotation name.text span)
  | _ => .error (.parser .outsideProduction span)

def annotation (decls : List String) :=
  annotationUsing (fun name => decide (name ∈ decls))

theorem annotationUsing_list (decls : List String) (context : CoreContext) (position : Nat)
    (span : Surface0.Span) (ty : Ty) :
    annotationUsing (fun name => decide (name ∈ decls)) context position span ty =
      annotation decls context position span ty := rfl

/-- A local binder must differ from declared structs and earlier locals and
be unreserved. The wildcard binds nothing. -/
def binderUsing (declared : String → Bool) (occupied : String → Bool) (name : String) (span : Surface0.Span) :
    Except RefusalCause (Option String) :=
  if name = "_" then .ok none
  else if declared name || occupied name then
    .error (.surface (.duplicateBinder name span))
  else if ¬ UnreservedLocalName name then .error (.surface (.reservedBinder name span))
  else .ok (some name)

def binder (decls : List String) (scope : Scope) (name : String) (span : Surface0.Span) :
    Except RefusalCause (Option String) :=
  if name = "_" then .ok none
  else
    letI : Decidable (Slice0Rules.FreshLocal (name, decls ++ scope.map Prod.fst)) :=
      inferInstanceAs (Decidable (name ∉ _))
    letI : Decidable (Slice0Rules.UnreservedLocal name) := inferInstanceAs (Decidable (UnreservedLocalName name))
    if ¬ Slice0Rules.FreshLocal (name, decls ++ scope.map Prod.fst) then
      .error (.surface (.duplicateBinder name span))
    else if ¬ Slice0Rules.UnreservedLocal name then .error (.surface (.reservedBinder name span))
    else .ok (some name)

theorem binderUsing_list (decls : List String) (scope : Scope) (name : String)
    (span : Surface0.Span) :
    binderUsing (fun n => decide (n ∈ decls))
      (fun n => (pure (scope.lookup n) : WorkM (Option Var)).result.isSome) name span =
      binder decls scope name span := by
  change binderUsing _ (fun n => (scope.lookup n).isSome) _ _ = _
  have localEq : (scope.lookup name).isSome = decide (name ∈ scope.map Prod.fst) :=
    Bool.eq_iff_iff.mpr (by
      rw [List.lookup_isSome_iff, decide_eq_true_eq, List.mem_map]
      simp only [beq_iff_eq]
      exact exists_congr fun p => and_congr_right fun _ => eq_comm)
  by_cases hdecl : name ∈ decls <;> by_cases hlocal : name ∈ scope.map Prod.fst <;>
    by_cases hreserved : UnreservedLocalName name <;>
    simp [binderUsing, binder, Slice0Rules.FreshLocal, Slice0Rules.UnreservedLocal, List.mem_append,
      hdecl, hlocal, hreserved, localEq]

/-- Final binding emission uses the count carried by preparation's state. -/
theorem State1.finishBindings_work (s : State1) :
    (WorkM.reverse s.bindings).cost = s.emitted.val := by
  rw [WorkM.reverse_cost, s.emitted_eq]

noncomputable def body1Using {ScopeIndex : Type} (resolve : ScopeIndex → String → WorkM (Option Var))
    (extend : String → Var → ScopeIndex → ScopeIndex) (declared : String → Bool) (declarations : List (Name × Surface0.Span))
    (context : CoreContext) (closeBrace : Surface0.Span) :
    ScopeIndex → State1 → List Surface1.Statement → Except RefusalCause StraightProgram
  | _, _, [] => throw (.surface (.fallthrough closeBrace))
  | scope, s, .bind name (.typed ty tySpan) rhs nameSpan _ _ :: rest => do
    let bound ← binderUsing declared (fun n => (resolve scope n).result.isSome) name nameSpan
    let ty ← annotationUsing declared context s.emitted.val tySpan ty
    let (rhs, s) ← expr1Using (resolve scope) s rhs
    match bound with
    | none =>
      body1Using resolve extend declared declarations context closeBrace scope
        (s.emit (.bind .wild ty rhs.expr) rhs.span nameSpan rhs.operands (.unnamed none) rhs.constructorSpan) rest
    | some written =>
      let (x, s) := s.fresh
      body1Using resolve extend declared declarations context closeBrace (extend written x scope)
        (s.emit (.bind (.name x) ty rhs.expr) rhs.span nameSpan rhs.operands (.named ⟨written⟩)
          rhs.constructorSpan) rest
  | scope, s, .bind name (.destructure _) rhs nameSpan _ _ :: rest => do
    unless declared name do throw (structUndeclared context s.emitted.val .binder name nameSpan)
    let (rhs, s) ← expr1Using (resolve scope) s rhs
    body1Using resolve extend declared declarations context closeBrace scope
      (s.emit (.destructure ⟨name⟩ rhs.expr) rhs.span nameSpan rhs.operands (.unnamed none)
        rhs.constructorSpan) rest
  | scope, s, .ret value _ span :: rest => do
    let (rhs, s) ← expr1Using (resolve scope) s value
    let (ret, s) := rhs.asAtom s
    if let next :: _ := rest then throw (.surface (.unreachable next.span))
    return ⟨declarations, (WorkM.reverse s.bindings).result, .ret ret.atom ret.span, span⟩
  | _, s, .call name site _ :: rest => do
    unless name = "abort" do throw (.surface (.unknownLocal name site))
    if let next :: _ := rest then throw (.surface (.unreachable next.span))
    return ⟨declarations, (WorkM.reverse s.bindings).result, .abort, site⟩

noncomputable def body1 (decls : List String) :=
  body1Using (fun scope name => pure (scope.lookup name)) (fun name x scope => (name, x) :: scope)
    (fun name => decide (name ∈ decls))

/-- A declaration refusal of Core's `ProgramPermitted@1`, at the declaration's written name. -/
def declRefusal (context : CoreContext) (d : Surface1.Decl) (refusal : Admission.Refusal) :
    RefusalCause :=
  .core context (surfaceFileSpan d.nameSpan) [] refusal

/-- A fixed allowance for the reservation check. The tables are the fixed
grammar words, intrinsic names and builtin types. Each comparison examines
at most the bytes of its fixed spelling. -/
def declarationReservationWork : Nat := 1024

def checkDeclarationWork (context : CoreContext) (index : Nat) (d : Surface1.Decl) :
    WorkM (Except RefusalCause Unit) :=
  (WorkM.charge declarationReservationWork).bind fun _ =>
    pure (if UnreservedLocalName d.name then .ok ()
      else .error (declRefusal context d (.reservedStructName index ⟨d.name⟩)))

def checkDeclaration (context : CoreContext) (index : Nat) (d : Surface1.Decl) :
    Except RefusalCause Unit × Nat :=
  let checked := checkDeclarationWork context index d
  (checked.result, checked.cost)

/-- Struct declarations, checked once in written order. At each index the name must differ from
every earlier declaration (`duplicateStructName`) and be unreserved (`reservedStructName`, OD153);
the tie priority at one declaration is Core's (`checkDeclsFrom`): the repeat, then the reservation.
`seen` holds the earlier names. Slice 1 structs have no fields, so Core's field check has nothing
to refuse (`Proofs.Surface1Preparation.prepareSurface1_checkDecls`). -/
def declsCheckedWithWork (context : CoreContext) :=
  NameTrie.checkDeclarations (fun d : Surface1.Decl => ⟨d.name⟩)
    (fun index d => declRefusal context d (.duplicateStructName index ⟨d.name⟩))
    (checkDeclaration context)

def declsChecked (context : CoreContext) (seen : NameTrie Unit) (index : Nat)
    (decls : List Surface1.Decl) : Except RefusalCause Unit :=
  (declsCheckedWithWork context seen index decls).1

theorem declsChecked_work_le (context : CoreContext) (seen : NameTrie Unit) (index : Nat)
    (decls : List Surface1.Decl) :
    (declsCheckedWithWork context seen index decls).2 ≤
      (decls.map fun d => NameTrie.declarationBudget ⟨d.name⟩ + declarationReservationWork).sum :=
  NameTrie.checkDeclarations_work_le _ _ _ (fun _ => declarationReservationWork)
    (fun _ _ => Nat.le_refl _) seen index decls

theorem declsChecked_cons (context : CoreContext) (seen : NameTrie Unit) (names : List String)
    (represents : seen.Represents (names.map Name.mk)) (index : Nat) (d : Surface1.Decl)
    (rest : List Surface1.Decl) :
    declsChecked context seen index (d :: rest) =
      if d.name ∈ names then .error (declRefusal context d (.duplicateStructName index ⟨d.name⟩))
      else if UnreservedLocalName d.name then
        declsChecked context (NameTrie.insert () (NameTrie.key ⟨d.name⟩) seen).1 (index + 1) rest
      else .error (declRefusal context d (.reservedStructName index ⟨d.name⟩)) := by
  have member : (⟨d.name⟩ : Name) ∈ names.map Name.mk ↔ d.name ∈ names := by
    simp [List.mem_map]
  simp only [declsChecked, declsCheckedWithWork, NameTrie.checkDeclarations_cons, represents ⟨d.name⟩,
    decide_eq_true_eq, member, checkDeclaration, checkDeclarationWork, WorkM.bind,
    WorkM.charge, Pure.pure, WorkM.pure]
  split
  · rfl
  · by_cases h : UnreservedLocalName d.name <;> simp [h]

/-- Emit declaration origins, charging one tick per declaration and one per
origin visited when restoring written order. -/
def declarationOriginsWithWork :
    List Surface1.Decl → List (Name × Surface0.Span) → Nat → WorkM (List (Name × Surface0.Span))
  | [], rows, work => WorkM.bind (WorkM.charge work) fun _ => WorkM.reverse rows
  | d :: rest, rows, work =>
    declarationOriginsWithWork rest ((⟨d.name⟩, d.nameSpan) :: rows) (work + 1)

theorem declarationOrigins_result (decls : List Surface1.Decl)
    (rows : List (Name × Surface0.Span)) (work : Nat) :
    (declarationOriginsWithWork decls rows work).result =
      rows.reverse ++ decls.map (fun d => (⟨d.name⟩, d.nameSpan)) := by
  induction decls generalizing rows work with
  | nil => simp [declarationOriginsWithWork, WorkM.bind]
  | cons d rest ih => simp [declarationOriginsWithWork, ih, List.reverse_cons, List.append_assoc]

theorem declarationOrigins_work (decls : List Surface1.Decl)
    (rows : List (Name × Surface0.Span)) (work : Nat) :
    (declarationOriginsWithWork decls rows work).cost = work + rows.length + 2 * decls.length := by
  induction decls generalizing rows work with
  | nil => simp [declarationOriginsWithWork, WorkM.bind, WorkM.charge]
  | cons d rest ih => simp [declarationOriginsWithWork, ih]; omega

/-- Query the validated declaration index and charge UTF-8 key encoding and
trie nodes inspected. -/
def declaredWithWork (index : NameTrie Unit) (name : String) : WorkM Bool :=
  (NameTrie.lookupName ⟨name⟩ index).bind fun checked => pure checked.isSome

theorem declared_work_le (index : NameTrie Unit) (name : String) :
    (declaredWithWork index name).cost ≤ 33 * name.utf8ByteSize + 1 := by
  have bound := NameTrie.lookup_work_le (NameTrie.key ⟨name⟩) index
  rw [NameTrie.key_length] at bound
  change _ ≤ 8 * name.utf8ByteSize + 1 at bound
  change (NameTrie.lookupName ⟨name⟩ index).cost + 0 ≤ _
  rw [NameTrie.lookupName_cost, Nat.add_zero]
  change 25 * name.utf8ByteSize + _ ≤ _
  omega

/-- Encoding a written local costs 25 ticks per UTF-8 byte. Trie lookup
then charges for the actual nodes visited. -/
def resolveLocalWithWork (index : NameTrie Var) (name : String) : WorkM (Option Var) :=
  NameTrie.lookupName ⟨name⟩ index

theorem resolveLocal_work_le (index : NameTrie Var) (name : String) :
    (resolveLocalWithWork index name).cost ≤ 33 * name.utf8ByteSize + 1 := by
  have bound := NameTrie.lookup_work_le (NameTrie.key ⟨name⟩) index
  rw [NameTrie.key_length] at bound
  change _ ≤ 8 * name.utf8ByteSize + 1 at bound
  change 25 * name.utf8ByteSize + _ ≤ _
  exact Nat.le_trans (Nat.add_le_add_left bound _) (by omega)

def extendLocalsWithWork (name : String) (x : Var) (index : NameTrie Var) : WorkM (NameTrie Var) :=
  NameTrie.insertName ⟨name⟩ x index

theorem extendLocals_work (name : String) (x : Var) (index : NameTrie Var) :
    (extendLocalsWithWork name x index).cost = 41 * name.utf8ByteSize + 2 := by
  simp only [extendLocalsWithWork, NameTrie.insertName_cost, NameTrie.insert_work_eq, NameTrie.key_length]
  change 25 * name.utf8ByteSize + 2 * (8 * name.utf8ByteSize + 1) = _
  omega

private theorem resolveLocal_extend (scope : Scope) (index : NameTrie Var)
    (represents : ∀ n, (resolveLocalWithWork index n).result = scope.lookup n)
    (name : String) (x : Var) (query : String) :
    (resolveLocalWithWork (extendLocalsWithWork name x index).result query).result =
      ((name, x) :: scope).lookup query := by
  simp only [resolveLocalWithWork, extendLocalsWithWork, NameTrie.lookupName_result, NameTrie.insertName_result,
    NameTrie.lookup_insert, NameTrie.key_inj, List.lookup_cons]
  by_cases eq : query = name
  · simp [eq]
  · have unequal : (query == name) = false := by simp [eq]
    simpa [resolveLocalWithWork, NameTrie.lookupName_result, eq, unequal] using represents query

private def lowerLeft0 (rhs : Rhs) (s : State) (right : Surface0.Expr) : LocatedAtom × State :=
  match right with
  | .add .. =>
    let ((x, span), s) := rhs.bind s
    (⟨.var x, span⟩, s)
  | .integer .. | .local .. => rhs.asAtom s

private def expr0Work (scope : NameTrie Var) (s : State) :
    Surface0.Expr → ExceptT RefusalCause WorkM (Rhs × State)
  | .integer n suffix span => do
    WorkM.charge 1
    if suffix.isSome then throw (.surface (.integerSuffix span))
    else return (.atom ⟨.lit n, span⟩, s)
  | .local name span => do
    let found ← liftM (resolveLocalWithWork scope name)
    match found with
    | some x => return (.atom ⟨.var x, span⟩, s)
    | none => throw (.surface (.unknownLocal name span))
  | .add left right site => do
    WorkM.charge 3
    let (lhs, s) ← expr0Work scope s left
    let (a, s) := lowerLeft0 lhs s right
    let (rhs, s) ← expr0Work scope s right
    let (b, s) := rhs.asAtom s
    return (.add a b site, s)

private def body0Work (scope : NameTrie Var) (s : State) (closeBrace : Surface0.Span) :
    List Statement → ExceptT RefusalCause WorkM EarlyProgram
  | [] => do
    WorkM.charge 1
    throw (.surface (.fallthrough closeBrace))
  | .bind binding _ :: rest => do
    WorkM.charge (declarationReservationWork + 2)
    letI : Decidable (Slice0Rules.NamedBinding binding.name) := inferInstanceAs (Decidable (binding.name ≠ "_"))
    unless Slice0Rules.NamedBinding binding.name do throw (.surface (.wildcard binding.span))
    let existing ← liftM (resolveLocalWithWork scope binding.name)
    if existing.isSome then throw (.surface (.duplicateBinder binding.name binding.span))
    letI : Decidable (Slice0Rules.UnreservedLocal binding.name) := inferInstanceAs (Decidable (UnreservedLocalName binding.name))
    unless Slice0Rules.UnreservedLocal binding.name do throw (.surface (.reservedBinder binding.name binding.span))
    let (rhs, s) ← expr0Work scope s binding.rhs
    let ((x, _), s) := rhs.bind s (some binding.span) (.named ⟨binding.name⟩)
    let scope ← liftM (extendLocalsWithWork binding.name x scope)
    body0Work scope s closeBrace rest
  | .ret value span :: rest => do
    WorkM.charge 2
    let (rhs, s) ← expr0Work scope s value
    let (ret, s) := rhs.asAtom s
    if let some next := rest.head? then
      throw (.surface (.unreachable next.span))
    let rows ← liftM (WorkM.reverse s.bindings)
    return ⟨rows, ret.atom, span, ret.span⟩

/-- The production Slice 0 preparation, with a persistent index of written
locals and one metered reversal of the emitted rows. -/
def prepareSurface0Work (ast : Surface0.Program) : WorkM (Except RefusalCause EarlyProgram) :=
  (WorkM.charge 2).bind fun _ =>
    letI : Decidable (Slice0Rules.EntryName ast.name) := inferInstanceAs (Decidable (ast.name = "main"))
    if Slice0Rules.EntryName ast.name then (body0Work .empty {} ast.closeBrace ast.body).run
    else pure (.error (.surface (.unexpectedEntry ast.nameSpan)))

private theorem expr0Work_result (scope : Scope) (index : NameTrie Var)
    (represents : ∀ name, (resolveLocalWithWork index name).result = scope.lookup name)
    (e : Surface0.Expr) (s : State) :
    (expr0Work index s e).run.result = expr scope s e := by
  induction e generalizing s with
  | integer n suffix span => cases suffix <;> rfl
  | «local» name span =>
    simp only [expr0Work, expr, Bind.bind, WorkM.except_bind, WorkM.except_lift,
      represents, Except.bind]
    cases scope.lookup name <;> rfl
  | add left right site ihL ihR =>
    simp only [expr0Work, expr, WorkM.except_lift, WorkM.except_bind, WorkM.except_pure, ihL,
      Bind.bind, Except.bind, Pure.pure, Except.pure]
    cases expr scope s left with
    | error => rfl
    | ok pair =>
      rcases pair with ⟨lhs, s⟩
      cases right <;> simp only [lowerLeft0, ihR] <;>
        split <;> rfl

private theorem body0Work_result (scope : Scope) (index : NameTrie Var)
    (represents : ∀ name, (resolveLocalWithWork index name).result = scope.lookup name)
    (statements : List Statement) (s : State) (closeBrace : Surface0.Span) :
    (body0Work index s closeBrace statements).run.result = body scope s closeBrace statements := by
  induction statements generalizing scope index s with
  | nil => rfl
  | cons statement rest ih =>
    cases statement with
    | bind b span =>
      have occupied : (scope.lookup b.name).isSome = true ↔ b.name ∈ scope.map Prod.fst := by
        rw [show ((scope.lookup b.name).isSome = true) = ((scope.lookup b.name).isSome : Prop) from rfl,
          List.lookup_isSome_iff, List.mem_map]
        simp only [beq_iff_eq]
        exact ⟨fun ⟨p, hp, eq⟩ => ⟨p, hp, eq.symm⟩,
          fun ⟨p, hp, eq⟩ => ⟨p, hp, eq.symm⟩⟩
      by_cases named : Slice0Rules.NamedBinding b.name
      · by_cases fresh : b.name ∈ scope.map Prod.fst
        · simp only [body0Work, body, named, ↓reduceIte, WorkM.except_bind, WorkM.except_lift,
            WorkM.except_pure, represents, occupied, fresh, WorkM.except_throw,
            Bind.bind, Except.bind, Pure.pure, Except.pure]
          rfl
        · by_cases legal : Slice0Rules.UnreservedLocal b.name
          · simp only [body0Work, body, named, legal, ↓reduceIte, WorkM.except_bind,
              WorkM.except_lift, WorkM.except_pure,
              represents, occupied, fresh,
              Bind.bind, Except.bind, Pure.pure, Except.pure, expr0Work_result scope index represents]
            split
            · rfl
            · exact ih _ _ (resolveLocal_extend scope index represents _ _) _
          · simp only [body0Work, body, named, legal, ↓reduceIte, WorkM.except_bind,
              WorkM.except_lift, WorkM.except_pure, represents, occupied, fresh,
              WorkM.except_throw, Bind.bind, Except.bind, Pure.pure, Except.pure]
            rfl
      · simp only [body0Work, body, named, ↓reduceIte, WorkM.except_bind,
          WorkM.except_lift, WorkM.except_throw, Bind.bind, Except.bind]
        rfl
    | ret e span =>
      simp only [body0Work, body, WorkM.except_lift, WorkM.except_bind,
        expr0Work_result _ _ represents, Bind.bind, Except.bind]
      split
      · rfl
      · cases rest with
        | nil => simp only [List.head?, WorkM.except_bind, WorkM.except_lift, WorkM.reverse_result]; rfl
        | cons next tail => rfl

private def earlyResultRows : Except RefusalCause EarlyProgram → Nat
  | .error _ => 0
  | .ok body => body.bindings.length

private theorem body0Work_result_rows (scope : NameTrie Var) (s : State)
    (closeBrace : Surface0.Span) (statements : List Statement) :
    earlyResultRows (body0Work scope s closeBrace statements).run.result ≤
      (body0Work scope s closeBrace statements).run.cost := by
  induction statements generalizing scope s with
  | nil => exact Nat.zero_le _
  | cons statement rest ih =>
    cases statement with
    | bind b span =>
      by_cases named : Slice0Rules.NamedBinding b.name
      · by_cases occupied : (resolveLocalWithWork scope b.name).result.isSome = true
        · simp [body0Work, named, occupied, Bind.bind, Pure.pure, WorkM.pure, WorkM.except_bind,
            WorkM.except_bind_cost, WorkM.except_pure, WorkM.except_lift, WorkM.except_lift_cost,
            Except.bind, earlyResultRows]
        · by_cases legal : Slice0Rules.UnreservedLocal b.name
          · cases h : (expr0Work scope s b.rhs).run.result with
            | error =>
              simp [body0Work, named, occupied, legal, h, Bind.bind, Pure.pure, WorkM.except_bind, WorkM.except_bind_cost, WorkM.except_pure, WorkM.except_lift, WorkM.except_lift_cost,
                Except.bind, earlyResultRows]
            | ok pair =>
              obtain ⟨rhs, next⟩ := pair
              simp [body0Work, named, occupied, legal, h, Bind.bind, Pure.pure, WorkM.except_bind, WorkM.except_bind_cost, WorkM.except_pure, WorkM.except_lift, WorkM.except_lift_cost,
                Except.bind]
              let bound := rhs.bind next (some b.span) (.named ⟨b.name⟩)
              have tail := ih (extendLocalsWithWork b.name bound.1.1 scope).result bound.2
              exact Nat.le_trans tail (Nat.le_trans (Nat.le_add_left _ _)
                (Nat.le_trans (Nat.le_add_left _ _)
                  (Nat.le_trans (Nat.le_add_left _ _) (Nat.le_add_left _ _))))
          · simp [body0Work, named, occupied, legal, Bind.bind, Pure.pure, WorkM.pure, WorkM.except_bind,
              WorkM.except_bind_cost, WorkM.except_pure, WorkM.except_lift, WorkM.except_lift_cost, Except.bind, earlyResultRows]
      · simp [body0Work, named, Bind.bind, Pure.pure, WorkM.pure, WorkM.except_bind,
          WorkM.except_bind_cost, WorkM.except_lift, WorkM.except_lift_cost, Except.bind, earlyResultRows]
    | ret atom span =>
      cases h : (expr0Work scope s atom).run.result with
      | error =>
        simp [body0Work, h, Bind.bind, Pure.pure, WorkM.except_bind, WorkM.except_bind_cost,
          WorkM.except_lift, WorkM.except_lift_cost, Except.bind, earlyResultRows]
      | ok pair =>
        obtain ⟨rhs, next⟩ := pair
        cases rest <;>
          simp [body0Work, h, Bind.bind, Pure.pure, WorkM.pure, WorkM.except_bind, WorkM.except_bind_cost,
            WorkM.except_lift, WorkM.except_lift_cost, Except.bind, WorkM.except_pure, earlyResultRows] <;> omega

theorem prepareSurface0Work_result_rows (ast : Surface0.Program) :
    earlyResultRows (prepareSurface0Work ast).result ≤ (prepareSurface0Work ast).cost := by
  simp only [prepareSurface0Work, WorkM.bind, WorkM.charge]
  split
  · exact Nat.le_trans (body0Work_result_rows _ _ _ _) (Nat.le_add_left _ _)
  · exact Nat.zero_le _

theorem prepareSurface0Work_result (ast : Surface0.Program) (purpose : Purpose) :
    (prepareSurface0Work ast).result = prepareSurface0Reference ast purpose := by
  by_cases entry : Slice0Rules.EntryName ast.name
  · simp only [prepareSurface0Work, prepareSurface0Reference, entry, ↓reduceIte,
      WorkM.bind, Bind.bind, Except.bind, Pure.pure, Except.pure]
    exact body0Work_result [] .empty (fun n => by
      simp only [resolveLocalWithWork, NameTrie.lookupName_result]
      cases NameTrie.key ⟨n⟩ <;> rfl) _ _ _
  · simp only [prepareSurface0Work, prepareSurface0Reference, entry, ↓reduceIte,
      WorkM.bind, Bind.bind, Except.bind]
    rfl

/-- Check Slice 0 surface rules left to right, including temporary
materialization and the written spans of all emitted operations. -/
def prepareSurface0 (ast : Surface0.Program) (_purpose : Purpose := .admission) :
    Except RefusalCause EarlyProgram :=
  (prepareSurface0Work ast).finish

theorem prepareSurface0_eq_reference (ast : Surface0.Program) (purpose : Purpose) :
    prepareSurface0 ast purpose = prepareSurface0Reference ast purpose :=
  prepareSurface0Work_result ast purpose

theorem prepareSurface0_purpose_indep (ast : Surface0.Program) (p₁ p₂ : Purpose) :
    prepareSurface0 ast p₁ = prepareSurface0 ast p₂ := rfl

/-- The budget counts visits, temporary emissions and written lookup bytes. -/
def expr0Budget : Surface0.Expr → Nat
  | .integer .. => 1
  | .local name _ => 33 * name.utf8ByteSize + 1
  | .add lhs rhs _ => 5 + expr0Budget lhs + expr0Budget rhs

private def State.rowCount (s : State) : Nat := s.bindings.length

private theorem bind_rowCount (rhs : Rhs) (s : State)
    (decl : Option Surface0.Span) (name : ConstructName) :
    (rhs.bind s decl name).2.rowCount = s.rowCount + 1 := by
  cases rhs <;> rfl

private theorem asAtom_rowCount (rhs : Rhs) (s : State) :
    (rhs.asAtom s).2.rowCount ≤ s.rowCount + 1 := by
  cases rhs <;> simp [Rhs.asAtom, bind_rowCount]

private theorem expr0Work_bound (index : NameTrie Var) (e : Surface0.Expr) (s : State) :
    let run := (expr0Work index s e).run
    run.cost + (match run.result with | .error _ => 0 | .ok (_, next) => next.rowCount) ≤
      s.rowCount + expr0Budget e := by
  dsimp only
  induction e generalizing s with
  | integer n suffix span =>
    cases suffix with
    | none => exact Nat.le_of_eq (Nat.add_comm 1 s.rowCount)
    | some => exact Nat.le_add_left 1 s.rowCount
  | «local» name span =>
    have looked := resolveLocal_work_le index name
    simp only [expr0Work, Bind.bind, Pure.pure, WorkM.except_bind_cost, WorkM.except_lift,
      WorkM.except_lift_cost, expr0Budget,
      WorkM.except_bind, Except.bind]
    cases (resolveLocalWithWork index name).result with
    | none =>
      change (resolveLocalWithWork index name).cost + 0 + 0 + 0 ≤ _
      omega
    | some _ =>
      change (resolveLocalWithWork index name).cost + 0 + 0 + s.rowCount ≤ _
      omega
  | add left right site ihL ihR =>
    have leftBound := ihL s
    simp only [expr0Work, Bind.bind, Pure.pure, WorkM.except_bind_cost, WorkM.except_lift,
      WorkM.except_lift_cost, WorkM.charge_cost, WorkM.except_bind, Except.bind]
    cases leftResult : (expr0Work index s left).run.result with
    | error =>
      simp only [leftResult, expr0Budget] at leftBound ⊢
      omega
    | ok pair =>
      obtain ⟨lhs, next⟩ := pair
      have loweredBound : (lowerLeft0 lhs next right).2.rowCount ≤ next.rowCount + 1 := by
        cases right with
        | add => exact Nat.le_of_eq (bind_rowCount lhs next _ _)
        | integer | «local» => exact asAtom_rowCount lhs next
      simp only [leftResult, expr0Budget, WorkM.except_pure_cost, WorkM.except_pure] at leftBound ⊢
      have rightBound := ihR (lowerLeft0 lhs next right).2
      cases rightResult : (expr0Work index (lowerLeft0 lhs next right).2 right).run.result with
      | error =>
        simp only [rightResult] at rightBound ⊢
        omega
      | ok pair =>
        obtain ⟨rhs, after⟩ := pair
        have final := asAtom_rowCount rhs after
        simp only [rightResult] at rightBound ⊢
        omega

/-- Allowance for a left-to-right pass. A binding reserves the fixed grammar
checks, one lookup and insertion by written byte length, and one emitted row. -/
def body0Budget : List Statement → Nat
  | [] => 1
  | .bind b _ :: rest =>
    declarationReservationWork + 6 + 74 * b.name.utf8ByteSize + expr0Budget b.rhs + body0Budget rest
  | .ret e _ :: _ => 3 + expr0Budget e

private theorem body0Work_bound (index : NameTrie Var) (s : State) (closeBrace : Surface0.Span)
    (statements : List Statement) :
    (body0Work index s closeBrace statements).run.cost ≤ s.rowCount + body0Budget statements := by
  induction statements generalizing index s with
  | nil =>
    have cost : (body0Work index s closeBrace []).run.cost = 1 := rfl
    rw [cost, body0Budget]
    omega
  | cons statement rest ih =>
    cases statement with
    | bind b span =>
      have looked := resolveLocal_work_le index b.name
      have rhsBound := expr0Work_bound index b.rhs s
      dsimp only at rhsBound
      simp only [body0Work, body0Budget, Bind.bind, Pure.pure, WorkM.except_bind_cost,
        WorkM.except_lift, WorkM.except_lift_cost,
        WorkM.charge_cost, Nat.add_zero]
      by_cases named : Slice0Rules.NamedBinding b.name
      · simp only [named, ↓reduceIte, WorkM.except_pure, WorkM.except_pure_cost, Nat.zero_add]
        split
        · simp only [WorkM.except_bind_cost, WorkM.except_throw, WorkM.except_throw_cost, Nat.zero_add]
          omega
        · simp only [WorkM.except_bind_cost]
          by_cases legal : Slice0Rules.UnreservedLocal b.name
          · simp only [legal, ↓reduceIte, WorkM.except_pure, WorkM.except_pure_cost, Nat.zero_add]
            cases rhsResult : (expr0Work index s b.rhs).run.result with
            | error =>
              simp only [rhsResult] at rhsBound ⊢
              omega
            | ok pair =>
              obtain ⟨rhs, next⟩ := pair
              simp only [rhsResult, WorkM.except_lift, WorkM.except_lift_cost,
                Nat.add_zero, extendLocals_work] at rhsBound ⊢
              let bound := rhs.bind next (some b.span) (.named ⟨b.name⟩)
              let updated := (extendLocalsWithWork b.name bound.1.1 index).result
              let tail := (body0Work updated bound.2 closeBrace rest).run.cost
              have remaining : tail ≤ next.rowCount + 1 + body0Budget rest := by
                exact bind_rowCount rhs next _ _ ▸ ih updated bound.2
              change declarationReservationWork + 2 + ((resolveLocalWithWork index b.name).cost +
                ((expr0Work index s b.rhs).run.cost + (41 * b.name.utf8ByteSize + 2 + tail))) ≤ _
              omega
          · simp only [legal, ↓reduceIte, WorkM.except_throw_cost, WorkM.except_throw, Nat.zero_add]
            omega
      · simp only [named, ↓reduceIte, WorkM.except_throw_cost, WorkM.except_throw, Nat.zero_add]
        omega
    | ret e span =>
      have rhsBound := expr0Work_bound index e s
      dsimp only at rhsBound
      simp only [body0Work, body0Budget, Bind.bind, WorkM.except_bind_cost,
        WorkM.except_lift, WorkM.except_lift_cost, WorkM.charge_cost, Nat.add_zero]
      cases rhsResult : (expr0Work index s e).run.result with
      | error =>
        simp only [rhsResult] at rhsBound ⊢
        omega
      | ok pair =>
        obtain ⟨rhs, next⟩ := pair
        have final := asAtom_rowCount rhs next
        simp only [rhsResult] at rhsBound ⊢
        cases rest with
        | nil =>
          simp only [List.head?, WorkM.except_bind_cost, WorkM.except_lift_cost, WorkM.except_lift,
            WorkM.except_pure_cost, Pure.pure, Nat.add_zero, WorkM.reverse_cost]
          change 2 + ((expr0Work index s e).run.cost + (rhs.asAtom next).2.rowCount) ≤ _
          omega
        | cons hd tl =>
          change 2 + ((expr0Work index s e).run.cost + 0) ≤ _
          omega

theorem prepareSurface0_work_le (ast : Surface0.Program) :
    (prepareSurface0Work ast).cost ≤ 2 + body0Budget ast.body := by
  by_cases entry : Slice0Rules.EntryName ast.name
  · simp only [prepareSurface0Work, entry, ↓reduceIte, WorkM.bind, WorkM.charge]
    have body := body0Work_bound .empty {} ast.closeBrace ast.body
    simpa [State.rowCount] using Nat.add_le_add_left body 2
  · simp only [prepareSurface0Work, entry, ↓reduceIte, WorkM.bind, WorkM.charge,
      Pure.pure, WorkM.pure]
    omega

private theorem body1Using_localIndex (declared : String → Bool)
    (declarations : List (Name × Surface0.Span)) (context : CoreContext) (closeBrace : Surface0.Span)
    (scope : Scope) (index : NameTrie Var)
    (represents : ∀ name, (resolveLocalWithWork index name).result = scope.lookup name)
    (state : State1) (body : List Surface1.Statement) :
    body1Using resolveLocalWithWork (fun n x i => (extendLocalsWithWork n x i).result)
      declared declarations context closeBrace index state body =
    body1Using (fun s n => pure (s.lookup n)) (fun n x s => (n, x) :: s)
      declared declarations context closeBrace scope state body := by
  induction body generalizing scope index state with
  | nil => rfl
  | cons st rest ih =>
    have lookupEq := expr1Using_congr (r₁ := resolveLocalWithWork index)
      (r₂ := fun n => pure (scope.lookup n)) represents
    have occupiedEq : (fun n => (resolveLocalWithWork index n).result.isSome) =
        (fun n => (scope.lookup n).isSome) := funext fun n => congrArg Option.isSome (represents n)
    cases st with
    | bind name tail rhs nameSpan rhsSpan span =>
      cases tail with
      | typed ty tySpan =>
        simp only [body1Using, lookupEq, occupiedEq, Bind.bind, Except.bind, Pure.pure, WorkM.pure]
        split <;> rename_i result _
        · rfl
        · split
          · rfl
          · split
            · rfl
            · rename_i row _
              rcases row with ⟨lowered, next⟩
              cases result with
              | none => exact ih _ _ represents _
              | some name =>
                exact ih _ _ (resolveLocal_extend _ _ represents _ _) _
      | destructure close =>
        simp only [body1Using, lookupEq, Bind.bind, Except.bind]
        split
        · split
          · rfl
          · rename_i row _
            rcases row with ⟨lowered, next⟩
            exact ih _ _ represents _
        · rfl
    | ret value span whole => simp only [body1Using, lookupEq]
    | call name site span => rfl

/-- One measured binder check, with the same refusal priority as the list reference. -/
def checkBinderWithWork (declared occupied : String → WorkM Bool) (name : String)
    (span : Surface0.Span) : WorkM (Except RefusalCause (Option String)) :=
  (WorkM.charge 1).bind fun _ =>
    if name = "_" then pure (.ok none) else
      (declared name).bind fun inDecls =>
        if inDecls then pure (.error (.surface (.duplicateBinder name span))) else
          (occupied name).bind fun inScope =>
            if inScope then pure (.error (.surface (.duplicateBinder name span)))
            else
              (WorkM.charge declarationReservationWork).bind fun _ =>
                pure (if ¬ UnreservedLocalName name then .error (.surface (.reservedBinder name span))
                  else .ok (some name))

private def occupiedWithWork (resolve : String → WorkM (Option Var)) (name : String) : WorkM Bool :=
  (resolve name).bind fun value => pure value.isSome

private theorem occupiedWithWork_cost (resolve : String → WorkM (Option Var)) (name : String) :
    (occupiedWithWork resolve name).cost = (resolve name).cost := Nat.add_zero _

theorem checkBinder_result (declared occupied : String → WorkM Bool) (name : String)
    (span : Surface0.Span) :
    (checkBinderWithWork declared occupied name span).result =
      binderUsing (fun n => (declared n).result) (fun n => (occupied n).result) name span := by
  unfold checkBinderWithWork binderUsing
  split
  · rfl
  · cases hd : (declared name).result <;> cases hs : (occupied name).result <;> simp [hd, hs, WorkM.bind, Pure.pure, WorkM.pure]

def checkAnnotationWithWork (declared : String → WorkM Bool) (context : CoreContext)
    (position : Nat) (span : Surface0.Span) (ty : Ty) : WorkM (Except RefusalCause StraightType) :=
  match ty with
  | .struct name =>
    (declared name.text).bind fun found =>
      (WorkM.charge 1).bind fun _ =>
        pure (if found then .ok (.nominal name)
          else .error (structUndeclared context position .annotation name.text span))
  | ty => (WorkM.charge 1).bind fun _ => pure (annotationUsing (fun _ => false) context position span ty)

theorem checkAnnotation_result (declared : String → WorkM Bool) (context : CoreContext)
    (position : Nat) (span : Surface0.Span) (ty : Ty) :
    (checkAnnotationWithWork declared context position span ty).result =
      annotationUsing (fun n => (declared n).result) context position span ty := by
  cases ty with
  | scalar sty => cases sty with | bool => rfl | int t => cases t <;> rfl
  | struct => rfl

private def body1RowWithWork {ScopeIndex : Type} (resolve : ScopeIndex → String → WorkM (Option Var))
    (extend : String → Var → ScopeIndex → WorkM ScopeIndex) (declared : String → WorkM Bool)
    (declarations : List (Name × Surface0.Span)) (context : CoreContext) :
    ScopeIndex × State1 → Surface1.Statement → List Surface1.Statement →
      WorkM (Sum (Except RefusalCause StraightProgram) (ScopeIndex × State1))
  | (scope, s), .bind name (.typed ty tySpan) rhs nameSpan _ _, _ =>
    (checkBinderWithWork declared (occupiedWithWork (resolve scope)) name nameSpan).bind fun checked =>
      match checked with
      | .error err => (WorkM.charge 1).bind fun _ => pure (.inl (.error err))
      | .ok bound =>
        (checkAnnotationWithWork declared context s.emitted.val tySpan ty).bind fun annotated =>
          match annotated with
          | .error err => (WorkM.charge 1).bind fun _ => pure (.inl (.error err))
          | .ok ty =>
            (expr1Work (resolve scope) s rhs).bind fun lowered =>
              (WorkM.charge 2).bind fun _ =>
                match lowered with
                | .error err => pure (.inl (.error err))
                | .ok (rhs, s) =>
                  let extended := match bound with
                    | none => pure scope
                    | some written => extend written ⟨s.next⟩ scope
                  extended.bind fun nextScope =>
                    let (binder, constructed) : Binder × ConstructName := match bound with
                      | none => (.wild, .unnamed none)
                      | some written => (.name ⟨s.next⟩, .named ⟨written⟩)
                    let s := match bound with | none => s | some _ => s.fresh.2
                    let next := s.emit (.bind binder ty rhs.expr) rhs.span nameSpan rhs.operands constructed rhs.constructorSpan
                    pure (.inr (nextScope, next))
  | (scope, s), .bind name (.destructure _) rhs nameSpan _ _, _ =>
    (declared name).bind fun found =>
      if !found then
        (WorkM.charge 1).bind fun _ =>
          pure (.inl (.error (structUndeclared context s.emitted.val .binder name nameSpan)))
      else
        (expr1Work (resolve scope) s rhs).bind fun lowered =>
          match lowered with
          | .error err => (WorkM.charge 1).bind fun _ => pure (.inl (.error err))
          | .ok (rhs, s) =>
            let next := s.emit (.destructure ⟨name⟩ rhs.expr) rhs.span nameSpan rhs.operands (.unnamed none)
              rhs.constructorSpan
            (WorkM.charge 2).bind fun _ => pure (.inr (scope, next))
  | (scope, s), .ret value _ span, rest =>
    (expr1Work (resolve scope) s value).bind fun lowered =>
      match lowered with
      | .error err => (WorkM.charge 1).bind fun _ => pure (.inl (.error err))
      | .ok (rhs, s) =>
        let (ret, next) := rhs.asAtom s
        match rest with
        | stmt :: _ =>
          (WorkM.charge 3).bind fun _ => pure (.inl (.error (.surface (.unreachable stmt.span))))
        | [] =>
          (WorkM.reverse next.bindings).bind fun bindings =>
            (WorkM.charge 3).bind fun _ =>
              pure (.inl (.ok ⟨declarations, bindings, .ret ret.atom ret.span, span⟩))
  | (_, s), .call name site _, rest =>
    if name ≠ "abort" then
      (WorkM.charge 6).bind fun _ => pure (.inl (.error (.surface (.unknownLocal name site))))
    else match rest with
    | next :: _ =>
      (WorkM.charge 7).bind fun _ => pure (.inl (.error (.surface (.unreachable next.span))))
    | [] =>
      (WorkM.reverse s.bindings).bind fun bindings =>
        (WorkM.charge 7).bind fun _ => pure (.inl (.ok ⟨declarations, bindings, .abort, site⟩))

private def surfaceFallthroughWithWork (closeBrace : Surface0.Span) :
    WorkM (Except RefusalCause StraightProgram) :=
  (WorkM.charge 1).bind fun _ => pure (.error (.surface (.fallthrough closeBrace)))

/-- Each refusal preserves work already performed by the statement and its
predecessors. The terminal case charges for reversing the emitted bindings. -/
def body1WithWork {ScopeIndex : Type} (resolve : ScopeIndex → String → WorkM (Option Var))
    (extend : String → Var → ScopeIndex → WorkM ScopeIndex) (declared : String → WorkM Bool)
    (declarations : List (Name × Surface0.Span)) (context : CoreContext) (closeBrace : Surface0.Span)
    (spent : WorkM Unit) (scope : ScopeIndex) (s : State1) (body : List Surface1.Statement) :
    WorkM (Except RefusalCause StraightProgram) :=
  spent.bind fun _ =>
    WorkM.loop (body1RowWithWork resolve extend declared declarations context)
      (fun _ => surfaceFallthroughWithWork closeBrace)
      (scope, s) body

private def straightResultRows : Except RefusalCause StraightProgram → Nat
  | .error _ => 0
  | .ok body => body.bindings.length

private theorem body1Row_result_rows {ScopeIndex : Type}
    (resolve : ScopeIndex → String → WorkM (Option Var))
    (extend : String → Var → ScopeIndex → WorkM ScopeIndex) (declared : String → WorkM Bool)
    (declarations : List (Name × Surface0.Span)) (context : CoreContext)
    (state : ScopeIndex × State1) (row : Surface1.Statement) (rest : List Surface1.Statement)
    (value : Except RefusalCause StraightProgram)
    (stopped : (body1RowWithWork resolve extend declared declarations context state row rest).result = .inl value) :
    straightResultRows value ≤ (body1RowWithWork resolve extend declared declarations context state row rest).cost := by
  obtain ⟨scope, state⟩ := state
  cases row with
  | bind name tail rhs nameSpan rhsSpan span =>
    cases tail <;>
      simp only [body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at stopped ⊢
    · split at stopped
      · cases stopped; exact Nat.zero_le _
      · split at stopped
        · cases stopped; exact Nat.zero_le _
        · split at stopped <;> cases stopped
          exact Nat.zero_le _
    · split at stopped
      · cases stopped; exact Nat.zero_le _
      · split at stopped <;> cases stopped
        exact Nat.zero_le _
  | ret valueExpr operand span =>
    simp only [body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at stopped ⊢
    split at stopped
    · cases stopped; exact Nat.zero_le _
    · rename_i result next _he
      cases rest with
      | cons row tail => cases stopped; exact Nat.zero_le _
      | nil =>
        cases stopped
        simp only [straightResultRows, WorkM.reverse_result, WorkM.reverse_cost, List.length_reverse]
        omega
  | call name site span =>
    simp only [body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at stopped ⊢
    split at stopped
    · cases stopped; exact Nat.zero_le _
    · rename_i abort
      cases rest with
      | cons row tail => cases stopped; exact Nat.zero_le _
      | nil =>
        cases stopped
        simp only [abort, ↓reduceIte, straightResultRows, WorkM.reverse_result, WorkM.reverse_cost, List.length_reverse]
        omega

private theorem body1WithWork_result_rows {ScopeIndex : Type}
    (resolve : ScopeIndex → String → WorkM (Option Var))
    (extend : String → Var → ScopeIndex → WorkM ScopeIndex) (declared : String → WorkM Bool)
    (declarations : List (Name × Surface0.Span)) (context : CoreContext) (closeBrace : Surface0.Span)
    (spent : WorkM Unit) (scope : ScopeIndex) (s : State1) (body : List Surface1.Statement) :
    straightResultRows (body1WithWork resolve extend declared declarations context closeBrace spent scope s body).result ≤
      (body1WithWork resolve extend declared declarations context closeBrace spent scope s body).cost := by
  simp only [body1WithWork, WorkM.bind]
  exact Nat.le_trans
    (WorkM.loop_resultCost _ _ straightResultRows (fun _ => Nat.zero_le _)
      (body1Row_result_rows resolve extend declared declarations context) _ _)
    (Nat.le_add_left _ _)

theorem body1WithWork_result {ScopeIndex : Type} (resolve : ScopeIndex → String → WorkM (Option Var))
    (extend : String → Var → ScopeIndex → WorkM ScopeIndex) (declared : String → WorkM Bool)
    (declarations : List (Name × Surface0.Span)) (context : CoreContext) (closeBrace : Surface0.Span)
    (spent : WorkM Unit) (scope : ScopeIndex) (s : State1) (body : List Surface1.Statement) :
    (body1WithWork resolve extend declared declarations context closeBrace spent scope s body).result =
      body1Using resolve (fun n x i => (extend n x i).result) (fun n => (declared n).result)
        declarations context closeBrace scope s body := by
  induction body generalizing spent scope s with
  | nil => rfl
  | cons stmt rest ih =>
    cases stmt with
    | bind name tail rhs nameSpan rhsSpan span =>
      cases tail with
      | typed ty tySpan =>
        simp only [body1WithWork, WorkM.loop_cons, body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.add_zero, ← expr1WithWork_resultProjection, ← expr1WithWork_costProjection, body1Using, Bind.bind, Except.bind]
        have binder := checkBinder_result declared (occupiedWithWork (resolve scope)) name nameSpan
        change _ = binderUsing _ (fun n => (resolve scope n).result.isSome) _ _ at binder
        rw [← binder]
        cases hb : (checkBinderWithWork declared (occupiedWithWork (resolve scope)) name nameSpan).result with
        | error => rfl
        | ok bound =>
          rw [← checkAnnotation_result declared context s.emitted.val tySpan ty]
          cases ha : (checkAnnotationWithWork declared context s.emitted.val tySpan ty).result with
          | error => rfl
          | ok ty =>
            unfold expr1Using
            cases he : (expr1WithWork (resolve scope) s rhs).1 with
            | error => rfl
            | ok pair =>
              obtain ⟨lowered, state⟩ := pair
              cases bound <;>
                simpa only [body1WithWork, State1.fresh, WorkM.bind, Pure.pure, WorkM.pure] using ih (pure ()) _ _
      | destructure close =>
        simp only [body1WithWork, WorkM.loop_cons, body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.add_zero, ← expr1WithWork_resultProjection, ← expr1WithWork_costProjection, body1Using, Bind.bind, Except.bind, Bool.not_eq_true', expr1Using]
        by_cases found : (declared name).result = true
        · simp only [found, Bool.true_eq_false, ↓reduceIte]
          cases he : (expr1WithWork (resolve scope) s rhs).1 with
          | error => rfl
          | ok pair =>
            obtain ⟨lowered, state⟩ := pair
            simpa only [body1WithWork, WorkM.bind, Pure.pure, WorkM.pure] using ih (pure ()) _ _
        · have absent : (declared name).result = false := by cases eq : (declared name).result <;> simp_all
          simp [absent, throw, throwThe, MonadExceptOf.throw]
    | ret value operand span =>
      simp only [body1WithWork, WorkM.loop_cons, body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.add_zero, ← expr1WithWork_resultProjection, ← expr1WithWork_costProjection, body1Using, expr1Using, Bind.bind, Except.bind]
      cases he : (expr1WithWork (resolve scope) s value).1 with
      | error => rfl
      | ok pair => cases pair; cases rest <;> rfl
    | call name site span =>
      simp only [body1WithWork, WorkM.loop_cons, body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.add_zero, body1Using, Bind.bind, Except.bind]
      by_cases h : name = "abort"
      · subst name; cases rest <;> rfl
      · simp [h, Ne, throw, throwThe, MonadExceptOf.throw]

private theorem checkBinder_work_le (declared occupied : String → WorkM Bool)
    (hd : ∀ n, (declared n).cost ≤ 33 * n.utf8ByteSize + 1)
    (hl : ∀ n, (occupied n).cost ≤ 33 * n.utf8ByteSize + 1)
    (name : String) (span : Surface0.Span) :
    (checkBinderWithWork declared occupied name span).cost ≤ 66 * name.utf8ByteSize + declarationReservationWork + 3 := by
  have decl := hd name
  have localWork := hl name
  by_cases blank : name = "_"
  · simp [checkBinderWithWork, blank, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  · by_cases d : (declared name).result = true
    · simp only [checkBinderWithWork, blank, d, ↓reduceIte, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
      omega
    · by_cases l : (occupied name).result = true <;>
        simp only [checkBinderWithWork, blank, d, l, Bool.false_eq_true, ↓reduceIte, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] <;> omega

private theorem checkBinder_name (declared occupied : String → WorkM Bool) (name : String)
    (span : Surface0.Span) (written : String)
    (accepted : (checkBinderWithWork declared occupied name span).result = .ok (some written)) :
    written = name := by
  by_cases blank : name = "_" <;> by_cases d : (declared name).result = true <;>
    by_cases l : (occupied name).result = true <;> by_cases r : UnreservedLocalName name <;>
    simp_all [checkBinderWithWork, WorkM.bind, Pure.pure, WorkM.pure]

def annotationBudget : Ty → Nat
  | .struct name => 33 * name.text.utf8ByteSize + 2
  | _ => 1

private theorem checkAnnotation_work_le (declared : String → WorkM Bool)
    (bound : ∀ n, (declared n).cost ≤ 33 * n.utf8ByteSize + 1)
    (context : CoreContext) (position : Nat) (span : Surface0.Span) (ty : Ty) :
    (checkAnnotationWithWork declared context position span ty).cost ≤ annotationBudget ty := by
  cases ty
  · exact Nat.le_refl _
  · exact Nat.add_le_add_right (bound _) 1

def bodyStatementBudget : Surface1.Statement → Nat
  | .bind name (.typed ty _) rhs .. =>
    107 * name.utf8ByteSize + declarationReservationWork + annotationBudget ty + 8 + 2 * expr1Budget rhs
  | .bind name (.destructure _) rhs .. => 33 * name.utf8ByteSize + 4 + 2 * expr1Budget rhs
  | .ret value .. => 2 * expr1Budget value + 4
  | .call .. => 7

/-- Emitted rows form a potential that pays for the final reversal. The input
budget includes each expression visit twice, once for lowering and once to
cover materialized rows that may survive until the final reversal. -/
theorem body1_work_le {ScopeIndex : Type} (resolve : ScopeIndex → String → WorkM (Option Var))
    (extend : String → Var → ScopeIndex → WorkM ScopeIndex) (declared : String → WorkM Bool)
    (look : ∀ i n, (resolve i n).2 ≤ 33 * n.utf8ByteSize + 1)
    (insert : ∀ n x i, (extend n x i).cost ≤ 41 * n.utf8ByteSize + 2)
    (lookupDecl : ∀ n, (declared n).cost ≤ 33 * n.utf8ByteSize + 1)
    (declarations : List (Name × Surface0.Span)) (context : CoreContext) (closeBrace : Surface0.Span)
    (spent : WorkM Unit) (scope : ScopeIndex) (s : State1) (body : List Surface1.Statement) :
    (body1WithWork resolve extend declared declarations context closeBrace spent scope s body).cost ≤
      spent.cost + s.emitted.val + (body.map bodyStatementBudget).sum + 1 := by
  induction body generalizing spent scope s with
  | nil => simp [body1WithWork, surfaceFallthroughWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  | cons stmt rest ih =>
    simp only [List.map_cons, List.sum_cons]
    cases stmt with
    | bind name tail rhs nameSpan rhsSpan span =>
      have expr := expr1_work_le (resolve scope) (look scope) rhs s
      cases tail with
      | typed ty tySpan =>
        let occ := occupiedWithWork (resolve scope)
        have bind := checkBinder_work_le declared occ lookupDecl (fun n => by simpa only [occ, occupiedWithWork_cost] using look scope n) name nameSpan
        have anno := checkAnnotation_work_le declared lookupDecl context s.emitted.val tySpan ty
        simp only [body1WithWork, WorkM.loop_cons, body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.add_zero, ← expr1WithWork_resultProjection, ← expr1WithWork_costProjection, bodyStatementBudget]
        cases hb : (checkBinderWithWork declared occ name nameSpan).result with
        | error =>
          simp only [occ] at hb bind
          simp only
          omega
        | ok bound =>
          have binderName : ∀ n, bound = some n → n = name := fun n eq =>
            checkBinder_name declared occ name nameSpan n (hb.trans (congrArg Except.ok eq))
          simp only [occ] at hb bind
          simp only
          cases ha : (checkAnnotationWithWork declared context s.emitted.val tySpan ty).result with
          | error => simp only; omega
          | ok checked =>
            simp only
            cases he : (expr1WithWork (resolve scope) s rhs).1 with
            | error => simp only; omega
            | ok pair =>
              obtain ⟨rhs', state⟩ := pair
              have rows := expr1_emitted_le _ _ _ he
              cases bound with
              | none =>
                have tail := ih (pure ()) scope (state.emit (.bind .wild checked rhs'.expr) rhs'.span nameSpan
                  rhs'.operands (.unnamed none) rhs'.constructorSpan)
                simp only [body1WithWork, WorkM.bind, State1.emit, Pure.pure, WorkM.pure, Nat.zero_add] at tail ⊢
                omega
              | some written =>
                have same := binderName written rfl
                subst written
                have addLocal := insert name ⟨state.next⟩ scope
                have tail := ih (pure ()) (extend name ⟨state.next⟩ scope).result
                  (state.fresh.2.emit (.bind (.name ⟨state.next⟩) checked rhs'.expr) rhs'.span
                    nameSpan rhs'.operands (.named ⟨name⟩) rhs'.constructorSpan)
                simp only [body1WithWork, WorkM.bind, State1.emit, State1.fresh, Pure.pure, WorkM.pure, Nat.zero_add] at tail ⊢
                omega
      | destructure close =>
        have decl := lookupDecl name
        simp only [body1WithWork, WorkM.loop_cons, body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.add_zero, ← expr1WithWork_resultProjection, ← expr1WithWork_costProjection, bodyStatementBudget]
        by_cases missing : (!(declared name).result) = true
        · simp only [missing, ↓reduceIte]
          change spent.cost + (declared name).cost + 1 ≤ _
          omega
        · simp only [missing, Bool.false_eq_true, ↓reduceIte]
          cases he : (expr1WithWork (resolve scope) s rhs).1 with
          | error => simp only; omega
          | ok pair =>
            obtain ⟨rhs', state⟩ := pair
            have rows := expr1_emitted_le _ _ _ he
            have tail := ih (pure ())
              scope (state.emit (.destructure ⟨name⟩ rhs'.expr) rhs'.span nameSpan
              rhs'.operands (.unnamed none) rhs'.constructorSpan)
            simp only [body1WithWork, WorkM.bind, State1.emit, Pure.pure, WorkM.pure, Nat.zero_add] at tail ⊢
            omega
    | ret value operand span =>
      have expr := expr1_work_le (resolve scope) (look scope) value s
      simp only [body1WithWork, WorkM.loop_cons, body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.add_zero, ← expr1WithWork_resultProjection, ← expr1WithWork_costProjection, bodyStatementBudget]
      cases he : (expr1WithWork (resolve scope) s value).1 with
      | error =>
        change spent.cost + (expr1WithWork (resolve scope) s value).2 + 1 ≤ _
        omega
      | ok pair =>
        obtain ⟨rhs', state⟩ := pair
        have rows := expr1_emitted_le _ _ _ he
        have endRow := rhs'.asAtom_emitted_le state
        cases rest
        · simp only [State1.finishBindings_work]
          omega
        · change spent.cost + (expr1WithWork (resolve scope) s value).2 + 3 ≤ _
          omega
    | call name site span =>
      simp only [body1WithWork, WorkM.loop_cons, body1RowWithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure, Nat.add_zero, bodyStatementBudget]
      split
      · change spent.cost + 6 ≤ _; omega
      · cases rest
        · simp only [State1.finishBindings_work]
          omega
        · change spent.cost + 7 ≤ _
          omega

/-- Measure preparation in written order. Refusal retains the diagnostic
pre-scan, declaration and body work executed before the first failure. -/
def prepareSurface1WithWork (src : Surface1.SourceProgram) :
    WorkM (Except RefusalCause StraightProgram) :=
  WorkM.bind (bodyContextWithWork src.body) fun context =>
    let indexed := NameTrie.indexDeclarationsWork (fun d : Surface1.Decl => ⟨d.name⟩)
      (fun i d => declRefusal context d (.duplicateStructName i ⟨d.name⟩))
      (checkDeclarationWork context) .empty 0 src.decls
    WorkM.bind indexed fun index =>
      match index with
      | .error issue => pure (.error issue)
      | .ok index =>
        WorkM.bind (WorkM.charge 4) fun _ =>
          letI : Decidable (Slice0Rules.EntryName src.name) := inferInstanceAs (Decidable (src.name = "main"))
          if ¬ Slice0Rules.EntryName src.name then pure (.error (.surface (.unexpectedEntry src.nameSpan)))
          else
            WorkM.bind (declarationOriginsWithWork src.decls [] 0) fun declarations =>
              body1WithWork resolveLocalWithWork extendLocalsWithWork
                (declaredWithWork index) declarations context src.closeBrace (pure ()) .empty { emitted := ⟨0, rfl⟩ } src.body

/-- The registered preparation result is the projection of the measured entry. -/
def prepareSurface1 (src : Surface1.SourceProgram) (_purpose : Purpose := .admission) :
    Except RefusalCause StraightProgram :=
  (prepareSurface1WithWork src).finish

/-- Closed structural budget from statement count, written identifier bytes,
expression shape, declarations and emitted rows. The same bound covers all
refusal branches and success. -/
theorem prepareSurface1_work_le (src : Surface1.SourceProgram) :
    (prepareSurface1WithWork src).cost ≤
      6 * src.body.length +
      (src.decls.map fun d => 49 * d.name.utf8ByteSize + 4 + declarationReservationWork).sum +
      2 * src.decls.length + (src.body.map bodyStatementBudget).sum + 6 := by
  letI : Decidable (Slice0Rules.EntryName src.name) := inferInstanceAs (Decidable (src.name = "main"))
  let context := bodyContext src.body
  let scan := NameTrie.indexDeclarations (fun d : Surface1.Decl => ⟨d.name⟩)
    (fun i d => declRefusal context d (.duplicateStructName i ⟨d.name⟩))
    (checkDeclaration context) .empty 0 src.decls
  have diagnostic := bodyContext_work_le src.body
  have declarations := NameTrie.indexDeclarations_work_le (fun d : Surface1.Decl => ⟨d.name⟩)
    (fun i d => declRefusal context d (.duplicateStructName i ⟨d.name⟩))
    (checkDeclaration context) (fun _ => declarationReservationWork)
    (fun _ _ => Nat.le_refl _) NameTrie.empty 0 src.decls
  change scan.2 ≤ (src.decls.map fun d => 49 * d.name.utf8ByteSize + 4 + declarationReservationWork).sum at declarations
  dsimp only [prepareSurface1WithWork, WorkM.bind, WorkM.charge, WorkM.account, Pure.pure, WorkM.pure]
  split
  · change (bodyContextWithWork src.body).cost + (scan.2 + 0) ≤ _
    omega
  · rename_i index _
    split
    · change (bodyContextWithWork src.body).cost + (scan.2 + (4 + 0)) ≤ _
      omega
    · have body := body1_work_le resolveLocalWithWork extendLocalsWithWork (declaredWithWork index)
        resolveLocal_work_le (fun n x i => Nat.le_of_eq (extendLocals_work n x i))
        (declared_work_le index) (declarationOriginsWithWork src.decls [] 0).result
        context src.closeBrace (pure ()) .empty {} src.body
      simp only [declarationOrigins_work, List.length_nil, Nat.add_zero, Nat.zero_add]
      let run := body1WithWork resolveLocalWithWork extendLocalsWithWork (declaredWithWork index)
        (declarationOriginsWithWork src.decls [] 0).result context src.closeBrace (pure ()) .empty {} src.body
      change run.cost ≤ 0 + (src.body.map bodyStatementBudget).sum + 1 at body
      change (bodyContextWithWork src.body).cost +
        (scan.2 + (4 + (2 * src.decls.length + run.cost))) ≤ _
      omega

theorem prepareSurface1WithWork_result_rows (src : Surface1.SourceProgram) :
    straightResultRows (prepareSurface1WithWork src).result ≤ (prepareSurface1WithWork src).cost := by
  dsimp only [prepareSurface1WithWork, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]
  split
  · exact Nat.zero_le _
  · rename_i index _
    split
    · exact Nat.zero_le _
    · have count := body1WithWork_result_rows resolveLocalWithWork extendLocalsWithWork
        (declaredWithWork index) (declarationOriginsWithWork src.decls [] 0).result
        (bodyContextWithWork src.body).result src.closeBrace (pure ()) .empty { emitted := ⟨0, rfl⟩ } src.body
      exact Nat.le_trans count (Nat.le_trans (Nat.le_add_left _ _)
        (Nat.le_trans (Nat.le_add_left _ _)
          (Nat.le_trans (Nat.le_add_left _ _) (Nat.le_add_left _ _))))

theorem prepareSurface1_eq (src : Surface1.SourceProgram) (purpose : Purpose) :
    prepareSurface1 src purpose = (do
      let context := bodyContext src.body
      declsChecked context .empty 0 src.decls
      letI : Decidable (Slice0Rules.EntryName src.name) :=
        inferInstanceAs (Decidable (src.name = "main"))
      unless Slice0Rules.EntryName src.name do throw (.surface (.unexpectedEntry src.nameSpan))
      body1 src.declNames (declarationOriginsWithWork src.decls [] 0).result context src.closeBrace
        [] {} src.body) := by
  unfold prepareSurface1 declsChecked declsCheckedWithWork NameTrie.checkDeclarations
  dsimp only [prepareSurface1WithWork, bodyContext, WorkM.finish, WorkM.bind, WorkM.account,
    WorkM.charge, Pure.pure, WorkM.pure]
  generalize hc : (bodyContextWithWork src.body).result = context
  let writtenName := fun d : Surface1.Decl => Name.mk d.name
  let duplicate := fun i d => declRefusal context d (.duplicateStructName i ⟨d.name⟩)
  have indexResult :
      (NameTrie.indexDeclarationsWork writtenName duplicate (checkDeclarationWork context) .empty 0 src.decls).result =
        (NameTrie.indexDeclarations writtenName duplicate (checkDeclaration context) .empty 0 src.decls).1 := rfl
  dsimp only [writtenName, duplicate] at indexResult
  rw [indexResult]
  cases hi : (NameTrie.indexDeclarations writtenName duplicate (checkDeclaration context) .empty 0 src.decls).1 with
  | error err => simp [Except.map, Bind.bind, Except.bind]
  | ok index =>
    have represents := NameTrie.indexDeclarations_represents _ _ _ .empty []
      NameTrie.represents_empty 0 _ hi
    have lookupEq : (fun name => (declaredWithWork index name).result) =
        (fun name => decide (name ∈ src.declNames)) := by
      funext name
      change (NameTrie.lookup (NameTrie.key ⟨name⟩) index).1.isSome = _
      rw [represents]
      simp [writtenName, Surface1.SourceProgram.declNames, List.mem_map]
    have localEq := body1Using_localIndex (fun name => (declaredWithWork index name).result)
      (declarationOriginsWithWork src.decls [] 0).result context src.closeBrace [] .empty
      (fun name => by simp only [resolveLocalWithWork, NameTrie.lookupName_result]; cases NameTrie.key ⟨name⟩ <;> rfl) {} src.body
    simp only [Except.map, Bind.bind, Except.bind, body1, body1WithWork_result]
    by_cases main : Slice0Rules.EntryName src.name
    · simp only [main, not_true_eq_false, ↓reduceIte, Except.pure]
      rw [lookupEq] at localEq
      have initial : ({ emitted := ⟨0, rfl⟩ } : State1) = {} := rfl
      rw [initial, lookupEq]
      exact localEq
    · simp [main, throw, throwThe, MonadExceptOf.throw]

theorem prepareSurface1_purpose_indep (src : Surface1.SourceProgram) (p₁ p₂ : Purpose) :
    prepareSurface1 src p₁ = prepareSurface1 src p₂ := rfl

private structure DenseState1 (s : State1) : Prop where
  count : s.next ≤ s.bindings.length
  rows : ∀ row ∈ s.bindings, row.statement.bound ≤ s.next

private theorem DenseState1.emit (s : State1) (dense : DenseState1 s)
    (statement : StraightBinding) (bound : statement.bound ≤ s.next)
    (operation declaration : Surface0.Span) (operands : List Surface0.Span)
    (name : ConstructName) (constructor : Option Surface0.Span) :
    DenseState1 (s.emit statement operation declaration operands name constructor) := by
  constructor
  · simpa [State1.emit] using Nat.le_succ_of_le dense.count
  · intro row included
    rcases List.mem_cons.mp included with rfl | tail
    · exact bound
    · exact dense.rows row tail

private theorem DenseState1.emitNamed (s : State1) (dense : DenseState1 s)
    (ty : StraightType) (rhs : Rhs1) (bound : rhs.expr.variableBound ≤ s.next)
    (nameSpan : Surface0.Span) (name : ConstructName) :
    DenseState1 (s.fresh.2.emit (.bind (.name s.fresh.1) ty rhs.expr)
      rhs.span nameSpan rhs.operands name rhs.constructorSpan) := by
  constructor
  · simpa [State1.fresh, State1.emit] using Nat.succ_le_succ dense.count
  · intro row included
    rcases List.mem_cons.mp included with rfl | tail
    · change max (s.next + 1) rhs.expr.variableBound ≤ s.next + 1
      exact Nat.max_le.mpr ⟨Nat.le_refl _, Nat.le_succ_of_le bound⟩
    · exact Nat.le_succ_of_le (dense.rows row tail)

private theorem Rhs1.bindTemp_dense (rhs : Rhs1) (s : State1) (dense : DenseState1 s)
    (bound : rhs.expr.variableBound ≤ s.next) :
    DenseState1 (rhs.bindTemp s).2 ∧ s.next ≤ (rhs.bindTemp s).2.next ∧
      atomBound (rhs.bindTemp s).1.atom ≤ (rhs.bindTemp s).2.next :=
  ⟨dense.emitNamed s .u8 rhs bound rhs.span (.unnamed none), Nat.le_succ _, Nat.le_refl _⟩

private theorem Rhs1.asAtom_dense (rhs : Rhs1) (s : State1) (dense : DenseState1 s)
    (bound : rhs.expr.variableBound ≤ s.next) :
    DenseState1 (rhs.asAtom s).2 ∧ s.next ≤ (rhs.asAtom s).2.next ∧
      atomBound (rhs.asAtom s).1.atom ≤ (rhs.asAtom s).2.next := by
  rcases rhs with (⟨_⟩ | ⟨_, _, _⟩) | _ | _
  · exact ⟨dense, Nat.le_refl _, bound⟩
  all_goals exact Rhs1.bindTemp_dense _ s dense bound

private theorem expr1Work_dense (resolve : String → WorkM (Option Var)) (s : State1)
    (expr : Surface1.Expr) (dense : DenseState1 s)
    (locals : ∀ name x, (resolve name).result = some x → x.id < s.next)
    {rhs : Rhs1} {out : State1} (accepted : (expr1Work resolve s expr).result = .ok (rhs, out)) :
    DenseState1 out ∧ s.next ≤ out.next ∧ rhs.expr.variableBound ≤ out.next := by
  induction expr generalizing s rhs out with
  | integer value suffix span =>
    simp only [expr1Work, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at accepted
    split at accepted
    · contradiction
    · cases accepted
      exact ⟨dense, Nat.le_refl _, Nat.zero_le _⟩
  | «local» name span =>
    simp only [expr1Work, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at accepted
    split at accepted
    · rename_i x found
      cases accepted
      exact ⟨dense, Nat.le_refl _, locals name x found⟩
    · contradiction
  | move name _ span =>
    simp only [expr1Work, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at accepted
    split at accepted
    · rename_i x found
      cases accepted
      exact ⟨dense, Nat.le_refl _, locals name x found⟩
    · contradiction
  | construct name span extent =>
    cases accepted
    exact ⟨dense, Nat.le_refl _, Nat.zero_le _⟩
  | add left right site ihL ihR =>
    simp only [expr1Work, WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure] at accepted
    cases foundL : (expr1Work resolve s left).result with
    | error => simp [foundL] at accepted
    | ok pair =>
      obtain ⟨lhs, state⟩ := pair
      have ⟨denseL, growthL, widthL⟩ := ihL s dense locals foundL
      let step := if right.materialized then lhs.bindTemp state else lhs.asAtom state
      have ⟨denseA, growthA, widthA⟩ : DenseState1 step.2 ∧ state.next ≤ step.2.next ∧
          atomBound step.1.atom ≤ step.2.next := by
        dsimp only [step]
        split
        · exact lhs.bindTemp_dense state denseL widthL
        · exact lhs.asAtom_dense state denseL widthL
      simp only [foundL] at accepted
      cases foundR : (expr1Work resolve step.2 right).result with
      | error =>
        dsimp only [step] at foundR
        simp [foundR] at accepted
      | ok pair =>
        obtain ⟨rhsR, stateR⟩ := pair
        have ⟨denseR, growthR, widthR⟩ := ihR step.2 denseA
          (fun name x found => Nat.lt_of_lt_of_le (locals name x found) (Nat.le_trans growthL growthA)) foundR
        have ⟨denseB, growthB, widthB⟩ := rhsR.asAtom_dense stateR denseR widthR
        dsimp only [step] at foundR
        simp only [foundR, Except.ok.injEq, Prod.mk.injEq] at accepted
        obtain ⟨rfl, rfl⟩ := accepted
        refine ⟨denseB, Nat.le_trans growthL (Nat.le_trans growthA (Nat.le_trans growthR growthB)), ?_⟩
        exact Nat.max_le.mpr ⟨Nat.le_trans widthA (Nat.le_trans growthR growthB), widthB⟩

private theorem body1_dense (decls : List String) (declarations : List (Name × Surface0.Span))
    (context : CoreContext) (closeBrace : Surface0.Span) (scope : Scope) (s : State1)
    (body : List Surface1.Statement) (dense : DenseState1 s)
    (locals : ∀ name x, scope.lookup name = some x → x.id < s.next)
    {out : StraightProgram} (accepted : body1 decls declarations context closeBrace scope s body = .ok out) :
    out.KeysCovered := by
  induction body generalizing scope s with
  | nil => simp [body1, body1Using, throw, throwThe, MonadExceptOf.throw] at accepted
  | cons statement rest ih =>
    change body1Using _ _ _ declarations context closeBrace scope s (statement :: rest) = .ok out at accepted
    cases statement with
    | bind name tail expr nameSpan rhsSpan span =>
      cases tail with
      | typed ty tySpan =>
        simp only [body1Using, Bind.bind, Except.bind] at accepted
        split at accepted
        · contradiction
        · rename_i binder _
          split at accepted
          · contradiction
          · rename_i ty _
            split at accepted
            · contradiction
            · rename_i pair lowered
              obtain ⟨rhs, state⟩ := pair
              have ⟨next, growth, bound⟩ := expr1Work_dense _ s expr dense locals lowered
              cases binder with
              | none =>
                exact ih scope _ (next.emit state _ (by exact Nat.max_le.mpr ⟨Nat.zero_le _, bound⟩)
                  _ _ _ _ _) (fun n x found => Nat.lt_of_lt_of_le (locals n x found) growth) accepted
              | some written =>
                apply ih _ _ (next.emitNamed state ty rhs bound nameSpan (.named ⟨written⟩)) _ accepted
                intro n x found
                simp only [List.lookup_cons] at found
                split at found
                · cases found
                  exact Nat.lt_succ_self _
                · exact Nat.lt_of_lt_of_le (locals n x found) (Nat.le_succ_of_le growth)
      | destructure close =>
        simp only [body1Using, Bind.bind, Except.bind] at accepted
        split at accepted
        · split at accepted
          · contradiction
          · rename_i pair lowered
            obtain ⟨rhs, state⟩ := pair
            have ⟨next, growth, bound⟩ := expr1Work_dense _ s expr dense locals lowered
            exact ih scope _ (next.emit state _ (by exact Nat.max_le.mpr ⟨Nat.zero_le _, bound⟩)
              _ _ _ _ _) (fun n x found => Nat.lt_of_lt_of_le (locals n x found) growth) accepted
        · simp [throw, throwThe, MonadExceptOf.throw] at accepted
    | ret expr valueSpan span =>
      simp only [body1Using, Bind.bind, Except.bind] at accepted
      split at accepted
      · contradiction
      · rename_i pair lowered
        obtain ⟨rhs, state⟩ := pair
        have ⟨next, _, bound⟩ := expr1Work_dense _ s expr dense locals lowered
        have ⟨final, _, retBound⟩ := rhs.asAtom_dense state next bound
        cases rest with
        | cons => simp [throw, throwThe, MonadExceptOf.throw] at accepted
        | nil =>
          simp only [Pure.pure, Except.pure, Except.ok.injEq, WorkM.reverse_result] at accepted
          subst out
          exact ⟨fun row included => by
              simpa only [List.length_reverse] using
                Nat.le_trans (final.rows row (List.mem_reverse.mp included)) final.count,
            by simpa only [StraightEnd.variableBound, List.length_reverse] using Nat.le_trans retBound final.count⟩
    | call name written span =>
      simp only [body1Using, Bind.bind, Except.bind, Pure.pure, Except.pure] at accepted
      split at accepted
      · cases rest with
        | cons => simp [throw, throwThe, MonadExceptOf.throw] at accepted
        | nil =>
          simp only [Except.ok.injEq, WorkM.reverse_result] at accepted
          subst out
          exact ⟨fun row included => by
              simpa only [List.length_reverse] using
                Nat.le_trans (dense.rows row (List.mem_reverse.mp included)) dense.count,
            Nat.zero_le _⟩
      · simp [throw, throwThe, MonadExceptOf.throw] at accepted

theorem prepareSurface1_keysCovered (source : Surface1.SourceProgram) {p : StraightProgram}
    (h : (prepareSurface1WithWork source).result = .ok p) : p.KeysCovered := by
  change prepareSurface1 source .admission = .ok p at h
  rw [prepareSurface1_eq] at h
  simp only [Bind.bind, Except.bind, Pure.pure, Except.pure] at h
  split at h
  · contradiction
  · split at h
    · contradiction
    · exact body1_dense _ _ _ _ [] {} _ ⟨Nat.le_refl _, by simp⟩ (by simp) h

/-! ### Written refusal order

`preparationChecks` lists every check Slice 1 preparation makes, in written order, with the
refusal each raises when it fails (`none` when it holds). It is computed from the written syntax
alone: a check's scope is the locals written before it, and a Core position is the written slot
(`Surface1.bindingSlots`). Declarations come first, by index, then the entry name, then each
statement in turn. Within a statement the checks follow the written order of what they inspect:
the binder, then the annotation or destructured struct name, then the operand's leaves from left
to right. Where two checks inspect the same token the tie priority is explicit: a binder's
freshness (`FreshLocal`) precedes its reservation (`UnreservedLocal`), and a declared struct's
novelty among earlier declarations precedes its reservation. A `return` or `abort()` is
followed by one reachability check on the next statement, and a body that runs out is checked for
fallthrough at its closing brace. Preparation refuses with the first failing check and succeeds
exactly when every check holds (`Proofs.Surface1Preparation.prepareSurface1_refusalOf`). -/

/-- The refusal a stage result carries, if any. -/
def refusalOf {α : Type} : Except RefusalCause α → Option RefusalCause
  | .error r => some r
  | .ok _ => none

/-- The first failing check of a written-order check list. -/
def firstRefusal (checks : List (Option RefusalCause)) : Option RefusalCause :=
  checks.findSome? id

/-- The checks of a written expression, at its leaves from left to right: an integer's suffix,
and each local or moved name's resolution among the locals `bound` before it. -/
def exprChecks (bound : List String) : Surface1.Expr → List (Option RefusalCause)
  | .integer _ suffix span => [suffix.map fun _ => .surface (.integerSuffix span)]
  | .local name span | .move name _ span =>
    [if name ∈ bound then none else some (.surface (.unknownLocal name span))]
  | .construct .. => []
  | .add left right _ => exprChecks bound left ++ exprChecks bound right

/-- The checks of a local binder: none for the wildcard; otherwise freshness among the declared
structs and earlier locals, then reservation. -/
def binderChecks (decls bound : List String) (name : String) (span : Surface0.Span) :
    List (Option RefusalCause) :=
  if name = "_" then []
  else [if name ∈ decls ++ bound then some (.surface (.duplicateBinder name span)) else none,
    if UnreservedLocalName name then none else some (.surface (.reservedBinder name span))]

/-- The check after a terminating statement: nothing may follow it. -/
def reachableCheck : List Surface1.Statement → Option RefusalCause
  | [] => none
  | next :: _ => some (.surface (.unreachable next.span))

/-- The refusal owed by a written annotation. -/
def annotationCheck (decls : List String) (context : CoreContext) (position : Nat)
    (span : Surface0.Span) : Ty → Option RefusalCause
  | .scalar (.int .u8) => none
  | .struct name =>
    if name.text ∈ decls then none
    else some (structUndeclared context position .annotation name.text span)
  | _ => some (.parser .outsideProduction span)

theorem annotationCheck_eq (decls : List String) (context : CoreContext) (position : Nat)
    (span : Surface0.Span) (ty : Ty) :
    annotationCheck decls context position span ty = refusalOf (annotation decls context position span ty) := by
  cases ty with
  | scalar ty =>
    cases ty with
    | bool => rfl
    | int t => cases t <;> rfl
  | struct name =>
    by_cases declared : name.text ∈ decls <;> simp [annotationCheck, annotation, annotationUsing, declared, refusalOf]

/-- The checks of a body, from the written slot `position` with the locals `bound` in scope. -/
def bodyChecks (decls : List String) (context : CoreContext) (closeBrace : Surface0.Span) :
    List String → Nat → List Surface1.Statement → List (Option RefusalCause)
  | _, _, [] => [some (.surface (.fallthrough closeBrace))]
  | bound, position, .bind name (.typed ty tySpan) rhs nameSpan _ _ :: rest =>
    binderChecks decls bound name nameSpan ++
      annotationCheck decls context position tySpan ty :: exprChecks bound rhs ++
      bodyChecks decls context closeBrace (if name = "_" then bound else name :: bound)
        (position + Surface1.bindingSlots rhs) rest
  | bound, position, .bind name (.destructure _) rhs nameSpan _ _ :: rest =>
    (if name ∈ decls then none else some (structUndeclared context position .binder name nameSpan)) ::
      exprChecks bound rhs ++
      bodyChecks decls context closeBrace bound (position + Surface1.bindingSlots rhs) rest
  | bound, _, .ret value _ _ :: rest => exprChecks bound value ++ [reachableCheck rest]
  | _, _, .call name site _ :: rest =>
    [if name = "abort" then none else some (.surface (.unknownLocal name site)), reachableCheck rest]

/-- The checks of each struct declaration, by index: its name is new among the names written
before it, then unreserved. -/
def declChecks (context : CoreContext) : List String → Nat → List Surface1.Decl → List (Option RefusalCause)
  | _, _, [] => []
  | earlier, index, d :: rest =>
    (if d.name ∈ earlier then some (declRefusal context d (.duplicateStructName index ⟨d.name⟩)) else none) ::
    (if UnreservedLocalName d.name then none
      else some (declRefusal context d (.reservedStructName index ⟨d.name⟩))) ::
      declChecks context (d.name :: earlier) (index + 1) rest

/-- Every preparation check of a Slice 1 program, in written order. -/
def preparationChecks (src : Surface1.SourceProgram) : List (Option RefusalCause) :=
  declChecks (bodyContext src.body) [] 0 src.decls ++
    (if src.name = "main" then none else some (.surface (.unexpectedEntry src.nameSpan))) ::
    bodyChecks src.declNames (bodyContext src.body) src.closeBrace [] 0 src.body

/-- All integer literals in a Slice 0 surface expression, in left-to-right source order. -/
def exprLiterals : Surface0.Expr → List (Nat × Surface0.Span)
  | .integer n _ span => [(n, span)]
  | .local _ _ => []
  | .add lhs rhs _ => exprLiterals lhs ++ exprLiterals rhs

/-- All integer literals in reachable statements of a Slice 0 body up to the first return,
in left-to-right source order. -/
def bodyLiterals : List Surface0.Statement → List (Nat × Surface0.Span)
  | [] => []
  | .bind b _ :: rest => exprLiterals b.rhs ++ bodyLiterals rest
  | .ret value _ :: _ => exprLiterals value

/-- All reachable integer literals of a Slice 0 surface program, in left-to-right source order. -/
def programLiterals (prog : Surface0.Program) : List (Nat × Surface0.Span) :=
  bodyLiterals prog.body

private def Rhs.literals : Rhs → List (Nat × Surface0.Span)
  | .atom a => atomLiterals a.atom a.span
  | .add l r _ => atomLiterals l.atom l.span ++ atomLiterals r.atom r.span

def atomBoundIn (bound : List Var) : Slice0.Atom → Prop
  | .lit _ => True
  | .var v => v ∈ bound

def exprBoundIn (bound : List Var) : Slice0.Expr → Prop
  | .atom a => atomBoundIn bound a
  | .add l r => atomBoundIn bound l ∧ atomBoundIn bound r

private def Rhs.boundIn (bound : List Var) : Rhs → Prop
  | .atom a => atomBoundIn bound a.atom
  | .add l r _ => atomBoundIn bound l.atom ∧ atomBoundIn bound r.atom

/-- Every binding introduces a variable fresh against earlier bindings and reads
only variables already bound. -/
def BindingsWellScoped (bound : List Var) : List LocatedBinding → Prop
  | [] => True
  | b :: rest =>
    b.statement.x ∉ bound ∧ exprBoundIn bound b.statement.e ∧
      BindingsWellScoped (b.statement.x :: bound) rest

private theorem atomBoundIn_mono {xs ys : List Var} {a : Slice0.Atom}
    (sub : ∀ v, v ∈ xs → v ∈ ys) (h : atomBoundIn xs a) : atomBoundIn ys a := by
  cases a with
  | lit _ => trivial
  | var v => exact sub v h

private theorem exprBoundIn_mono {xs ys : List Var} {e : Slice0.Expr}
    (sub : ∀ v, v ∈ xs → v ∈ ys) (h : exprBoundIn xs e) : exprBoundIn ys e := by
  cases e with
  | atom a => exact atomBoundIn_mono sub h
  | add l r => exact ⟨atomBoundIn_mono sub h.1, atomBoundIn_mono sub h.2⟩

private theorem BindingsWellScoped.append_singleton {bound : List Var} {bs : List LocatedBinding}
    {b : LocatedBinding} (hwf : BindingsWellScoped bound bs)
    (hfresh₁ : b.statement.x ∉ bound)
    (hfresh₂ : b.statement.x ∉ bs.map (·.statement.x))
    (hreads : exprBoundIn (bs.map (·.statement.x) ++ bound) b.statement.e) :
    BindingsWellScoped bound (bs ++ [b]) := by
  induction bs generalizing bound with
  | nil =>
    exact ⟨hfresh₁, by simpa using hreads, trivial⟩
  | cons c cs ih =>
    obtain ⟨hcFresh, hcReads, hcsWf⟩ := hwf
    simp only [List.map_cons, List.mem_cons, not_or] at hfresh₂
    refine ⟨hcFresh, hcReads, ih hcsWf ?_ hfresh₂.2 ?_⟩
    · intro hm
      rcases List.mem_cons.mp hm with hEq | hm
      · exact hfresh₂.1 hEq
      · exact hfresh₁ hm
    · apply exprBoundIn_mono _ hreads
      intro v hv
      simp only [List.map_cons, List.mem_append, List.mem_cons] at hv ⊢
      rcases hv with (rfl | hv) | hv
      · exact Or.inr (Or.inl rfl)
      · exact Or.inl hv
      · exact Or.inr (Or.inr hv)

private structure StateWF (scope : Scope) (s : State) : Prop where
  below : ∀ b ∈ s.bindings, b.statement.x.id < s.next
  wellScoped : BindingsWellScoped [] s.bindings.reverse
  scopeBound : ∀ p ∈ scope, p.2 ∈ s.bindings.map (·.statement.x)
  dense : s.next = s.bindings.length

private theorem Rhs.bind_spec (rhs : Rhs) (scope : Scope) (s : State)
    (decl : Option Surface0.Span) (name : ConstructName)
    (hs : StateWF scope s) (hr : rhs.boundIn (s.bindings.map (·.statement.x))) :
    let res := rhs.bind s decl name
    StateWF scope res.2 ∧
    res.1.1 ∈ res.2.bindings.map (·.statement.x) ∧
    (∀ v, v ∈ s.bindings.map (·.statement.x) → v ∈ res.2.bindings.map (·.statement.x)) ∧
    ∃ b, res.2.bindings.reverse = s.bindings.reverse ++ [b] ∧
      b.literals = rhs.literals := by
  have subRev : ∀ v, v ∈ s.bindings.map (·.statement.x) →
      v ∈ s.bindings.reverse.map (·.statement.x) ++ [] := by
    intro v hv
    simp only [List.append_nil, List.mem_map, List.mem_reverse] at hv ⊢
    exact hv
  have hnotInNext : (⟨s.next⟩ : Var) ∉ s.bindings.reverse.map (·.statement.x) := by
    intro hm
    simp only [List.mem_map, List.mem_reverse] at hm
    obtain ⟨b', hb', heq⟩ := hm
    have hlt := hs.below b' hb'
    rw [heq] at hlt
    exact Nat.lt_irrefl _ hlt
  cases rhs with
  | atom a =>
    let b : LocatedBinding := ⟨⟨⟨s.next⟩, .atom a.atom⟩, a.span, decl.getD a.span, (), name⟩
    have hwf : StateWF scope { s with next := s.next + 1, bindings := b :: s.bindings } := by
      refine ⟨?_, ?_, (fun p hp => List.mem_cons_of_mem _ (hs.scopeBound p hp)), by simp [hs.dense]⟩
      · intro b' hb'
        rcases List.mem_cons.mp hb' with rfl | hb'
        · exact Nat.lt_succ_self _
        · exact Nat.lt_trans (hs.below b' hb') (Nat.lt_succ_self _)
      · simp only [List.reverse_cons]
        exact hs.wellScoped.append_singleton (by simp) hnotInNext (atomBoundIn_mono subRev hr)
    refine ⟨hwf, List.mem_cons_self, fun v hv => List.mem_cons_of_mem _ hv, b, by simp [Rhs.bind, b], rfl⟩
  | add l r site =>
    let b : LocatedBinding := ⟨⟨⟨s.next⟩, .add l.atom r.atom⟩, site, decl.getD site, (l.span, r.span), name⟩
    have hwf : StateWF scope { s with next := s.next + 1, bindings := b :: s.bindings } := by
      refine ⟨?_, ?_, (fun p hp => List.mem_cons_of_mem _ (hs.scopeBound p hp)), by simp [hs.dense]⟩
      · intro b' hb'
        rcases List.mem_cons.mp hb' with rfl | hb'
        · exact Nat.lt_succ_self _
        · exact Nat.lt_trans (hs.below b' hb') (Nat.lt_succ_self _)
      · simp only [List.reverse_cons]
        exact hs.wellScoped.append_singleton (by simp) hnotInNext
          ⟨atomBoundIn_mono subRev hr.1, atomBoundIn_mono subRev hr.2⟩
    refine ⟨hwf, List.mem_cons_self, fun v hv => List.mem_cons_of_mem _ hv, b, by simp [Rhs.bind, b], rfl⟩

private theorem Rhs.asAtom_spec (rhs : Rhs) (scope : Scope) (s : State)
    (hs : StateWF scope s) (hr : rhs.boundIn (s.bindings.map (·.statement.x))) :
    let res := rhs.asAtom s
    StateWF scope res.2 ∧
    atomBoundIn (res.2.bindings.map (·.statement.x)) res.1.atom ∧
    (∀ v, v ∈ s.bindings.map (·.statement.x) → v ∈ res.2.bindings.map (·.statement.x)) ∧
    ∃ added, res.2.bindings.reverse = s.bindings.reverse ++ added ∧
      added.flatMap LocatedBinding.literals ++ atomLiterals res.1.atom res.1.span = rhs.literals ∧
      ((match rhs with | .atom _ => true | .add .. => false) = true → added = []) := by
  cases rhs with
  | atom a =>
    exact ⟨hs, hr, fun _ hv => hv, [], by simp [Rhs.asAtom], by simp [Rhs.asAtom, Rhs.literals], fun _ => rfl⟩
  | add l r site =>
    obtain ⟨hwf, hmem, hsub, b, hrev, hlit⟩ := Rhs.bind_spec (.add l r site) scope s none (.unnamed none) hs hr
    refine ⟨hwf, hmem, hsub, [b], hrev, ?_, fun h => by cases h⟩
    simp [Rhs.asAtom, hlit, atomLiterals]

private theorem lookup_mem_scope {scope : Scope} {name : String} {x : Var}
    (h : scope.lookup name = some x) : (name, x) ∈ scope := by
  induction scope with
  | nil => simp [List.lookup] at h
  | cons p rest ih =>
    obtain ⟨k, v⟩ := p
    simp only [List.lookup] at h
    split at h
    · rename_i heq
      cases h
      have : name = k := beq_iff_eq.mp heq
      subst this
      exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (ih h)

private theorem expr_spec (scope : Scope) (s : State) (e : Surface0.Expr)
    {rhs : Rhs} {s' : State}
    (hs : StateWF scope s) (he : expr scope s e = .ok (rhs, s')) :
    StateWF scope s' ∧
    rhs.boundIn (s'.bindings.map (·.statement.x)) ∧
    (∀ v, v ∈ s.bindings.map (·.statement.x) → v ∈ s'.bindings.map (·.statement.x)) ∧
    ∃ added,
      s'.bindings.reverse = s.bindings.reverse ++ added ∧
      added.flatMap LocatedBinding.literals ++ rhs.literals = exprLiterals e ∧
      ((match e with | .add .. => false | _ => true) = true →
        added = [] ∧ ∃ a, rhs = .atom a) := by
  induction e generalizing s rhs s' with
  | integer n suffix span =>
    unfold expr at he
    by_cases hsuf : suffix = none
    · simp only [Slice0Rules.ExpectedTypeLiteral, hsuf, not_true_eq_false, ↓reduceIte,
        Except.ok.injEq, Prod.mk.injEq] at he
      obtain ⟨rfl, rfl⟩ := he
      exact ⟨hs, trivial, fun _ hv => hv, [], by simp, by simp [Rhs.literals, atomLiterals, exprLiterals],
        fun _ => ⟨rfl, _, rfl⟩⟩
    · simp [Slice0Rules.ExpectedTypeLiteral, hsuf, throw, MonadExcept.throw, throwThe,
        MonadExceptOf.throw] at he
  | «local» name span =>
    unfold expr at he
    cases hlook : scope.lookup name with
    | none =>
      simp [hlook, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at he
    | some x =>
      simp only [hlook, Except.ok.injEq, Prod.mk.injEq] at he
      obtain ⟨rfl, rfl⟩ := he
      refine ⟨hs, hs.scopeBound (name, x) (lookup_mem_scope hlook), fun _ hv => hv,
        [], by simp, by simp [Rhs.literals, atomLiterals, exprLiterals], fun _ => ⟨rfl, _, rfl⟩⟩
  | add left right site ihl ihr =>
    unfold expr at he
    cases hl : expr scope s left with
    | error err => simp [hl, Bind.bind, Except.bind] at he
    | ok resL =>
      obtain ⟨lhs, s₁⟩ := resL
      simp only [hl, Bind.bind, Except.bind] at he
      obtain ⟨hwf₁, hbl, hsub₁, added₁, hrev₁, hlit₁, _⟩ := ihl s hs hl
      cases right with
      | add r₁ r₂ rsite =>
        dsimp only at he
        obtain ⟨hwf₂, haMem, hsub₂, bL, hrev₂, hlit₂⟩ :=
          Rhs.bind_spec lhs scope s₁ none (.unnamed none) hwf₁ hbl
        cases hr : expr scope (lhs.bind s₁).2 (.add r₁ r₂ rsite) with
        | error err => simp [hr] at he
        | ok resR =>
          obtain ⟨rhsR, s₃⟩ := resR
          simp only [hr, Pure.pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at he
          obtain ⟨rfl, rfl⟩ := he
          obtain ⟨hwf₃, hbr, hsub₃, added₂, hrev₃, hlit₃, _⟩ := ihr (lhs.bind s₁).2 hwf₂ hr
          obtain ⟨hwf₄, hbBound, hsub₄, addedB, hrev₄, hlit₄, _⟩ :=
            Rhs.asAtom_spec rhsR scope s₃ hwf₃ hbr
          refine ⟨hwf₄, ⟨hsub₄ _ (hsub₃ _ haMem), hbBound⟩,
            fun v hv => hsub₄ _ (hsub₃ _ (hsub₂ _ (hsub₁ _ hv))),
            added₁ ++ [bL] ++ added₂ ++ addedB, ?_, ?_, fun h => by cases h⟩
          · rw [hrev₄, hrev₃, hrev₂, hrev₁]
            simp only [List.append_assoc]
          · change (added₁ ++ [bL] ++ added₂ ++ addedB).flatMap LocatedBinding.literals ++
              (atomLiterals (.var (lhs.bind s₁).1.1) (lhs.bind s₁).1.2 ++
                atomLiterals (rhsR.asAtom s₃).1.atom (rhsR.asAtom s₃).1.span) =
              exprLiterals left ++ exprLiterals (.add r₁ r₂ rsite)
            calc (added₁ ++ [bL] ++ added₂ ++ addedB).flatMap LocatedBinding.literals ++
                  (atomLiterals (.var (lhs.bind s₁).1.1) (lhs.bind s₁).1.2 ++
                    atomLiterals (rhsR.asAtom s₃).1.atom (rhsR.asAtom s₃).1.span)
                = (added₁.flatMap LocatedBinding.literals ++ lhs.literals) ++
                    (added₂.flatMap LocatedBinding.literals ++
                      (addedB.flatMap LocatedBinding.literals ++
                        atomLiterals (rhsR.asAtom s₃).1.atom (rhsR.asAtom s₃).1.span)) := by
                  simp only [List.flatMap_append, List.flatMap_cons, List.flatMap_nil, List.append_nil,
                    atomLiterals, List.nil_append, List.append_assoc, hlit₂]
              _ = (added₁.flatMap LocatedBinding.literals ++ lhs.literals) ++
                    (added₂.flatMap LocatedBinding.literals ++ rhsR.literals) := by rw [hlit₄]
              _ = exprLiterals left ++ exprLiterals (.add r₁ r₂ rsite) := by rw [hlit₁, hlit₃]
      | integer n suffix rspan =>
        dsimp only at he
        obtain ⟨hwf₂, haBound, hsub₂, addedA, hrev₂, hlit₂, _⟩ :=
          Rhs.asAtom_spec lhs scope s₁ hwf₁ hbl
        cases hr : expr scope (lhs.asAtom s₁).2 (.integer n suffix rspan) with
        | error err => simp [hr] at he
        | ok resR =>
          obtain ⟨rhsR, s₃⟩ := resR
          simp only [hr, Pure.pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at he
          obtain ⟨rfl, rfl⟩ := he
          obtain ⟨hwf₃, hbr, hsub₃, added₂, hrev₃, hlit₃, hsimpleR⟩ := ihr (lhs.asAtom s₁).2 hwf₂ hr
          obtain ⟨rfl, bAtom, rfl⟩ := hsimpleR rfl
          obtain ⟨hwf₄, hbBound, hsub₄, addedB, hrev₄, hlit₄, hsimpleB⟩ :=
            Rhs.asAtom_spec (.atom bAtom) scope s₃ hwf₃ hbr
          have hBnil : addedB = [] := hsimpleB rfl
          subst hBnil
          refine ⟨hwf₄, ⟨atomBoundIn_mono (fun v hv => hsub₄ _ (hsub₃ _ hv)) haBound, hbBound⟩,
            fun v hv => hsub₄ _ (hsub₃ _ (hsub₂ _ (hsub₁ _ hv))),
            added₁ ++ addedA, ?_, ?_, fun h => by cases h⟩
          · rw [hrev₄, hrev₃, hrev₂, hrev₁]
            simp only [List.append_nil, List.append_assoc]
          · change (added₁ ++ addedA).flatMap LocatedBinding.literals ++
              (atomLiterals (lhs.asAtom s₁).1.atom (lhs.asAtom s₁).1.span ++
                atomLiterals ((Rhs.atom bAtom).asAtom s₃).1.atom ((Rhs.atom bAtom).asAtom s₃).1.span) =
              exprLiterals left ++ exprLiterals (.integer n suffix rspan)
            simp only [List.flatMap_append, List.flatMap_nil, List.nil_append] at hlit₃ hlit₄ ⊢
            rw [List.append_assoc, ← List.append_assoc (addedA.flatMap LocatedBinding.literals),
              hlit₂, ← List.append_assoc, hlit₁, hlit₄, hlit₃]
      | «local» name rspan =>
        dsimp only at he
        obtain ⟨hwf₂, haBound, hsub₂, addedA, hrev₂, hlit₂, _⟩ :=
          Rhs.asAtom_spec lhs scope s₁ hwf₁ hbl
        cases hr : expr scope (lhs.asAtom s₁).2 (.local name rspan) with
        | error err => simp [hr] at he
        | ok resR =>
          obtain ⟨rhsR, s₃⟩ := resR
          simp only [hr, Pure.pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at he
          obtain ⟨rfl, rfl⟩ := he
          obtain ⟨hwf₃, hbr, hsub₃, added₂, hrev₃, hlit₃, hsimpleR⟩ := ihr (lhs.asAtom s₁).2 hwf₂ hr
          obtain ⟨rfl, bAtom, rfl⟩ := hsimpleR rfl
          obtain ⟨hwf₄, hbBound, hsub₄, addedB, hrev₄, hlit₄, hsimpleB⟩ :=
            Rhs.asAtom_spec (.atom bAtom) scope s₃ hwf₃ hbr
          have hBnil : addedB = [] := hsimpleB rfl
          subst hBnil
          refine ⟨hwf₄, ⟨atomBoundIn_mono (fun v hv => hsub₄ _ (hsub₃ _ hv)) haBound, hbBound⟩,
            fun v hv => hsub₄ _ (hsub₃ _ (hsub₂ _ (hsub₁ _ hv))),
            added₁ ++ addedA, ?_, ?_, fun h => by cases h⟩
          · rw [hrev₄, hrev₃, hrev₂, hrev₁]
            simp only [List.append_nil, List.append_assoc]
          · change (added₁ ++ addedA).flatMap LocatedBinding.literals ++
              (atomLiterals (lhs.asAtom s₁).1.atom (lhs.asAtom s₁).1.span ++
                atomLiterals ((Rhs.atom bAtom).asAtom s₃).1.atom ((Rhs.atom bAtom).asAtom s₃).1.span) =
              exprLiterals left ++ exprLiterals (.local name rspan)
            simp only [List.flatMap_append, List.flatMap_nil, List.nil_append] at hlit₃ hlit₄ ⊢
            rw [List.append_assoc, ← List.append_assoc (addedA.flatMap LocatedBinding.literals),
              hlit₂, ← List.append_assoc, hlit₁, hlit₄, hlit₃]

private theorem body_spec (scope : Scope) (s : State) (closeBrace : Surface0.Span)
    (stmts : List Surface0.Statement) {p : EarlyProgram}
    (hs : StateWF scope s) (hb : body scope s closeBrace stmts = .ok p) :
    BindingsWellScoped [] p.bindings ∧
    atomBoundIn (p.bindings.map (·.statement.x)) p.ret ∧
    (∀ row ∈ p.bindings, row.statement.x.id < p.bindings.length) ∧
    p.literals = s.bindings.reverse.flatMap LocatedBinding.literals ++ bodyLiterals stmts := by
  induction stmts generalizing scope s with
  | nil =>
    simp [body, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at hb
  | cons stmt rest ih =>
    cases stmt with
    | bind binding stmtSpan =>
      unfold body at hb
      by_cases hnamed : Slice0Rules.NamedBinding binding.name
      · by_cases hdup : binding.name ∈ scope.map Prod.fst
        · simp [hnamed, hdup, Pure.pure, Except.pure, Bind.bind, Except.bind,
            throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at hb
        · by_cases hres : Slice0Rules.UnreservedLocal binding.name
          · simp only [hnamed, hdup, hres, ↓reduceIte,
              Pure.pure, Except.pure, Bind.bind, Except.bind] at hb
            cases he : expr scope s binding.rhs with
            | error err => simp [he] at hb
            | ok resE =>
              obtain ⟨rhs, s₁⟩ := resE
              simp only [he] at hb
              obtain ⟨hwf₁, hbr, _, added, hrev₁, hlit₁, _⟩ := expr_spec scope s binding.rhs hs he
              obtain ⟨hwf₂, hxMem, _, b, hrev₂, hlit₂⟩ :=
                Rhs.bind_spec rhs scope s₁ (some binding.span) (.named ⟨binding.name⟩) hwf₁ hbr
              have hwf₂' : StateWF ((binding.name, (rhs.bind s₁ (some binding.span) (.named ⟨binding.name⟩)).1.1) :: scope)
                  (rhs.bind s₁ (some binding.span) (.named ⟨binding.name⟩)).2 :=
                ⟨hwf₂.below, hwf₂.wellScoped, (fun q hq => by
                  rcases List.mem_cons.mp hq with rfl | hq
                  · exact hxMem
                  · exact hwf₂.scopeBound q hq), hwf₂.dense⟩
              obtain ⟨hwfP, hretP, dense, hlitP⟩ := ih _ _ hwf₂' hb
              refine ⟨hwfP, hretP, dense, ?_⟩
              rw [hlitP, hrev₂, hrev₁]
              simp only [List.flatMap_append, List.flatMap_cons, List.flatMap_nil, List.append_nil,
                hlit₂, bodyLiterals, List.append_assoc]
              rw [← List.append_assoc (added.flatMap LocatedBinding.literals), hlit₁]
          · simp [hnamed, hdup, hres, Pure.pure, Except.pure, Bind.bind, Except.bind,
              throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at hb
      · simp [hnamed, Bind.bind, Except.bind,
          throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at hb
    | ret value retSpan =>
      unfold body at hb
      cases he : expr scope s value with
      | error err => simp [he, Bind.bind, Except.bind] at hb
      | ok resE =>
        obtain ⟨rhs, s₁⟩ := resE
        simp only [he, Bind.bind, Except.bind] at hb
        cases rest with
        | cons next more =>
          simp [throw, MonadExcept.throw, throwThe, MonadExceptOf.throw] at hb
        | nil =>
          simp only [Pure.pure, Except.pure, Except.ok.injEq] at hb
          subst hb
          obtain ⟨hwf₁, hbr, _, added₁, hrev₁, hlit₁, _⟩ := expr_spec scope s value hs he
          obtain ⟨hwf₂, hretBound, _, added₂, hrev₂, hlit₂, _⟩ := Rhs.asAtom_spec rhs scope s₁ hwf₁ hbr
          refine ⟨hwf₂.wellScoped, ?_, ?_, ?_⟩
          · apply atomBoundIn_mono _ hretBound
            intro v hv
            simp only [List.mem_map, List.mem_reverse] at hv ⊢
            exact hv
          · intro row included
            simpa only [List.length_reverse, ← hwf₂.dense] using hwf₂.below row (List.mem_reverse.mp included)
          · simp only [EarlyProgram.literals, hrev₂, hrev₁, List.flatMap_append, bodyLiterals,
              List.append_assoc, hlit₂]
            rw [hlit₁]

/-- Left-to-right A-normalization preserves exact source-order literals and
well-scopedness across arbitrary nesting on both sides of `+`. -/
private theorem prepareSurface0_dense_spec (ast : Surface0.Program) (purpose : Purpose) {p : EarlyProgram}
    (h : prepareSurface0 ast purpose = .ok p) :
    BindingsWellScoped [] p.bindings ∧
    atomBoundIn (p.bindings.map (·.statement.x)) p.ret ∧
    (∀ row ∈ p.bindings, row.statement.x.id < p.bindings.length) ∧
    p.literals = programLiterals ast := by
  rw [prepareSurface0_eq_reference] at h
  unfold prepareSurface0Reference at h
  by_cases hname : Slice0Rules.EntryName ast.name
  · simp only [hname, ↓reduceIte, Pure.pure, Except.pure, Bind.bind, Except.bind] at h
    have hinit : StateWF [] {} := ⟨(fun _ hm => nomatch hm), trivial, (fun _ hm => nomatch hm), rfl⟩
    simpa [programLiterals] using body_spec [] {} ast.closeBrace ast.body hinit h
  · simp [hname, throw, MonadExcept.throw, throwThe, MonadExceptOf.throw,
      Bind.bind, Except.bind] at h


theorem prepareSurface0_spec (ast : Surface0.Program) (purpose : Purpose) {p : EarlyProgram}
    (h : prepareSurface0 ast purpose = .ok p) :
    BindingsWellScoped [] p.bindings ∧
    atomBoundIn (p.bindings.map (·.statement.x)) p.ret ∧
    p.literals = programLiterals ast := by
  obtain ⟨wellScoped, ret, _, literals⟩ := prepareSurface0_dense_spec ast purpose h
  exact ⟨wellScoped, ret, literals⟩

private theorem atomBound_le_of_boundIn {limit : Nat} {bound : List Var} {atom : Slice0.Atom}
    (valid : atomBoundIn bound atom) (ids : ∀ x ∈ bound, x.id < limit) :
    atomBound atom ≤ limit := by
  cases atom with
  | lit => exact Nat.zero_le _
  | var x => exact ids x valid

private theorem wellScopedRows_bounds {limit : Nat} {bound : List Var} {rows : List LocatedBinding}
    (wellScoped : BindingsWellScoped bound rows) (earlier : ∀ x ∈ bound, x.id < limit)
    (binders : ∀ row ∈ rows, row.statement.x.id < limit) :
    ∀ row ∈ rows, (StraightBinding.slice0 row.statement).bound ≤ limit := by
  induction rows generalizing bound with
  | nil => simp
  | cons head tail ih =>
    intro row member
    obtain ⟨_, reads, rest⟩ := wellScoped
    have id := binders head List.mem_cons_self
    rcases List.mem_cons.mp member with rfl | later
    · apply Nat.max_le.mpr
      refine ⟨id, ?_⟩
      change (StraightExpr.scalar row.statement.e).variableBound ≤ limit
      cases expr : row.statement.e with
      | atom atom =>
        rw [expr] at reads
        exact atomBound_le_of_boundIn reads earlier
      | add left right =>
        rw [expr] at reads
        exact Nat.max_le.mpr ⟨atomBound_le_of_boundIn reads.1 earlier, atomBound_le_of_boundIn reads.2 earlier⟩
    · exact ih rest (fun x included => by
        rcases List.mem_cons.mp included with rfl | before
        · exact id
        · exact earlier x before)
        (fun other included => binders other (List.mem_cons_of_mem _ included)) row later

theorem prepareSurface0_keysCovered (ast : Surface0.Program) {p : EarlyProgram}
    (h : (prepareSurface0Work ast).result = .ok p) :
    (AdmissionView.zero p).located.KeysCovered := by
  obtain ⟨wellScoped, ret, binders, _⟩ := prepareSurface0_dense_spec ast .admission h
  constructor
  · intro row included
    obtain ⟨original, mem, rfl⟩ := List.mem_map.mp included
    simp only [AdmissionView.located, List.length_map]
    exact wellScopedRows_bounds wellScoped (by simp) binders original mem
  · simp only [AdmissionView.located, StraightEnd.variableBound, List.length_map]
    apply atomBound_le_of_boundIn ret
    intro x included
    obtain ⟨row, mem, rfl⟩ := List.mem_map.mp included
    exact binders row mem

private theorem find?_append_eq {α : Type} (p : α → Bool) (xs ys : List α) :
    (xs ++ ys).find? p = match xs.find? p with | some a => some a | none => ys.find? p := by
  induction xs with
  | nil => rfl
  | cons x rest ih =>
    simp only [List.cons_append, List.find?_cons]
    cases p x <;> simp [ih]

private theorem lookup_none_of_not_mem_keys {κ α : Type} [DecidableEq κ] :
    ∀ (xs : AList κ α) {k : κ}, k ∉ List.map Prod.fst xs → AList.lookup xs k = none
  | [], _, _ => rfl
  | (a, _) :: rest, k, h => by
    simp only [List.map_cons, List.mem_cons, not_or] at h
    simp [AList.lookup, Ne.symm h.1, lookup_none_of_not_mem_keys rest h.2]

private theorem lookup_of_mem_keys {κ α : Type} [DecidableEq κ] :
    ∀ (xs : AList κ α) {k : κ}, k ∈ List.map Prod.fst xs → ∃ v, AList.lookup xs k = some v ∧ (k, v) ∈ xs
  | [], _, h => nomatch h
  | (a, v) :: rest, k, h => by
    by_cases eq : a = k
    · subst eq
      exact ⟨v, by simp [AList.lookup], List.mem_cons_self⟩
    · simp only [List.map_cons, List.mem_cons] at h
      rcases h with rfl | hrest
      · exact False.elim (eq rfl)
      · obtain ⟨w, hw, hmem⟩ := lookup_of_mem_keys rest hrest
        exact ⟨w, by simp [AList.lookup, eq, hw], List.mem_cons_of_mem _ hmem⟩

private theorem lookup_map_eq {κ α β : Type} [DecidableEq κ] (f : α → β) :
    ∀ (xs : AList κ α) (k : κ), AList.lookup (AList.map f xs) k = (AList.lookup xs k).map f
  | [], _ => rfl
  | (a, v) :: rest, k => by
    by_cases eq : a = k
    · simp [AList.map, AList.lookup, eq]
    · simp only [AList.map, List.map_cons, AList.lookup, eq, ↓reduceIte]
      exact lookup_map_eq f rest k

private theorem keys_update_eq {κ α : Type} [DecidableEq κ] (k : κ) (f : α → α) :
    ∀ (xs : AList κ α), List.map Prod.fst (AList.update xs k f) = List.map Prod.fst xs
  | [] => rfl
  | (a, v) :: rest => by
    by_cases eq : a = k
    · simp [AList.update, eq]
    · simp [AList.update, eq, keys_update_eq k f rest]

private def Slice0Ctx (Γ : Ctx) : Prop :=
  ∀ x entry, (x, entry) ∈ Γ → entry.ty = .scalar (.int .u8) ∧ entry.live = true

private theorem slice0Ctx_ctxMark {Γ : Ctx} (hΓ : Slice0Ctx Γ) (x : Var) :
    Slice0Ctx (ctxMark Γ x false) := by
  induction Γ with
  | nil => exact hΓ
  | cons p rest ih =>
    obtain ⟨k, v⟩ := p
    intro y entry he
    simp only [ctxMark, AList.update] at he
    split at he
    · rcases List.mem_cons.mp he with hEq | hrest
      · cases hEq
        obtain ⟨hty, hlive⟩ := hΓ k v List.mem_cons_self
        exact ⟨hty, by simpa [Entry.read] using hlive⟩
      · exact hΓ y entry (List.mem_cons_of_mem _ hrest)
    · rcases List.mem_cons.mp he with hEq | hrest
      · cases hEq
        exact hΓ k v List.mem_cons_self
      · exact ih (fun z e' he' => hΓ z e' (List.mem_cons_of_mem _ he')) y entry hrest

private theorem useAtom_slice0 {Γ : Ctx} {a : Slice0.Atom}
    (hΓ : Slice0Ctx Γ) (hbound : atomBoundIn (List.map Prod.fst Γ) a) :
    ∃ Γ', useAtom [] Γ a.toCore = .ok Γ' ∧ Slice0Ctx Γ' ∧ List.map Prod.fst Γ' = List.map Prod.fst Γ := by
  cases a with
  | lit n => exact ⟨Γ, rfl, hΓ, rfl⟩
  | var x =>
    obtain ⟨entry, hlook, hmem⟩ := lookup_of_mem_keys Γ hbound
    obtain ⟨hty, hlive⟩ := hΓ x entry hmem
    refine ⟨ctxMark Γ x false, ?_, slice0Ctx_ctxMark hΓ x, keys_update_eq x _ Γ⟩
    simp [Slice0.Atom.toCore, useAtom, hlook, hlive, hty, Ty.isCopy]

private theorem inferAddOperand_valid {Γ : Ctx} {a : Slice0.Atom} {span : Surface0.Span}
    (hΓ : Slice0Ctx Γ) (hbound : atomBoundIn (List.map Prod.fst Γ) a)
    (hok : (atomLiterals a span).find? (fun lit => !IntTy.u8.inRange lit.1) = none) :
    inferAddOperand Γ.tys a.toCore = .ok .u8 := by
  cases a with
  | lit n =>
    simp only [atomLiterals, List.find?_cons, List.find?_nil] at hok
    cases hr : IntTy.u8.inRange n
    · simp [hr] at hok
    · simp [Slice0.Atom.toCore, inferAddOperand, inferAtomType, hr]
  | var x =>
    obtain ⟨entry, hlook, hmem⟩ := lookup_of_mem_keys Γ hbound
    obtain ⟨hty, _⟩ := hΓ x entry hmem
    simp [Slice0.Atom.toCore, inferAddOperand, inferAtomType, Ctx.tys, lookup_map_eq, hlook, hty]

private def isBadLit (lit : Nat × Surface0.Span) : Bool := !IntTy.u8.inRange lit.1

private theorem checkStmt_bad_literal {Γ : Ctx} {b : LocatedBinding} {n : Nat} {span : Surface0.Span}
    (hΓ : Slice0Ctx Γ) (hfresh : b.statement.x ∉ List.map Prod.fst Γ)
    (hbound : exprBoundIn (List.map Prod.fst Γ) b.statement.e)
    (hbad : b.literals.find? isBadLit = some (n, span)) :
    ∃ slot reason,
      (∀ policy : ArithmeticPolicy,
        checkStmtWith policy.permits [] Γ b.statement.toCore = .error (.operand slot, reason)) ∧
      b.readSpans[slot]? = some (.int .u8 n, span) ∧
      (∀ pos, (CoreContext.slice0.rule (.atPosition pos (.operand slot) reason)).val =
        ⟨``Slice0Rules.LiteralTyped, 1⟩) ∧
      (∀ x, reason ≠ .unusedBinding x ∧ reason ≠ .liveLinearBinding x) := by
  have hf : Fresh Γ b.statement.x := lookup_none_of_not_mem_keys Γ hfresh
  rcases b with ⟨⟨x, e⟩, opSpan, declSpan, opSpans, cname⟩
  cases e with
  | atom a =>
    cases a with
    | var v => simp [LocatedBinding.literals, atomLiterals] at hbad
    | lit m =>
      simp only [LocatedBinding.literals, atomLiterals, List.find?_cons, List.find?_nil,
        isBadLit] at hbad
      cases hr : IntTy.u8.inRange m
      · simp only [hr, Bool.not_false, Option.some.injEq, Prod.mk.injEq] at hbad
        obtain ⟨rfl, rfl⟩ := hbad
        refine ⟨0, .literalOutOfRange .u8 m, ?_, ?_, (fun _ => rfl),
          (fun _ => ⟨(fun h => by cases h), (fun h => by cases h)⟩)⟩
        · intro policy
          simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, checkStmtWith, hf,
            checkStmtExprWith, requireExprType, inferExprType, inferAtomType, hr,
            Except.mapError, Bind.bind, Except.bind]
        · simp [LocatedBinding.readSpans, Slice0.Atom.toCore]
      · simp [hr] at hbad
  | add l r =>
    obtain ⟨ls, rs⟩ := opSpans
    simp only [LocatedBinding.literals, find?_append_eq] at hbad
    cases hlBad : (atomLiterals l ls).find? isBadLit with
    | some pairL =>
      rw [hlBad] at hbad
      cases hbad
      cases l with
      | var v => simp [atomLiterals] at hlBad
      | lit m =>
        simp only [atomLiterals, List.find?_cons, List.find?_nil, isBadLit] at hlBad
        cases hr : IntTy.u8.inRange m
        · simp only [hr, Bool.not_false, Option.some.injEq, Prod.mk.injEq] at hlBad
          obtain ⟨rfl, rfl⟩ := hlBad
          refine ⟨0, .additionOperandType (.int .u8 m) (.atomFailure (.outOfRange .u8 m)),
            ?_, ?_, (fun _ => rfl), (fun _ => ⟨(fun h => by cases h), (fun h => by cases h)⟩)⟩
          · intro policy
            simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, Slice0.Atom.toCore, checkStmtWith, hf,
              checkStmtExprWith, requireExprType, inferExprType, inferAddOperand, inferAtomType, hr,
              Except.mapError, Bind.bind, Except.bind]
          · simp [LocatedBinding.readSpans, Slice0.Atom.toCore]
        · simp [hr] at hlBad
    | none =>
      rw [hlBad] at hbad
      have hlOk : inferAddOperand Γ.tys l.toCore = .ok .u8 :=
        inferAddOperand_valid hΓ hbound.1 hlBad
      cases r with
      | var v => simp [atomLiterals] at hbad
      | lit k =>
        simp only [atomLiterals, List.find?_cons, List.find?_nil, isBadLit] at hbad
        cases hr : IntTy.u8.inRange k
        · simp only [hr, Bool.not_false, Option.some.injEq, Prod.mk.injEq] at hbad
          obtain ⟨rfl, rfl⟩ := hbad
          refine ⟨1, .additionOperandType (.int .u8 k) (.atomFailure (.outOfRange .u8 k)),
            ?_, ?_, (fun _ => rfl), (fun _ => ⟨(fun h => by cases h), (fun h => by cases h)⟩)⟩
          · intro policy
            simp only [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, ↓reduceIte,
              checkStmtExprWith, requireExprType, inferExprType, Except.mapError, hlOk, Bind.bind,
              Except.bind]
            simp [Slice0.Atom.toCore, inferAddOperand, inferAtomType, hr]
          · simp [LocatedBinding.readSpans, Slice0.Atom.toCore]
        · simp [hr] at hbad

private theorem checkStmt_good_literals {Γ : Ctx} {b : LocatedBinding}
    (hΓ : Slice0Ctx Γ) (hfresh : b.statement.x ∉ List.map Prod.fst Γ)
    (hbound : exprBoundIn (List.map Prod.fst Γ) b.statement.e)
    (hgood : b.literals.find? isBadLit = none) :
    ∃ Γ',
      checkStmtWith ArithmeticPolicy.runtime.permits [] Γ b.statement.toCore = .ok Γ' ∧
      Slice0Ctx Γ' ∧
      List.map Prod.fst Γ' = b.statement.x :: List.map Prod.fst Γ ∧
      (checkStmtWith ArithmeticPolicy.static.permits [] Γ b.statement.toCore = .ok Γ' ∨
        checkStmtWith ArithmeticPolicy.static.permits [] Γ b.statement.toCore =
          .error (.operation, .additionOverflowUnproven)) := by
  have hf : Fresh Γ b.statement.x := lookup_none_of_not_mem_keys Γ hfresh
  rcases b with ⟨⟨x, e⟩, opSpan, declSpan, opSpans, cname⟩
  cases e with
  | atom a =>
    have hreq : requireExprType [] Γ.tys (.scalar (.int .u8)) (.atom a.toCore) = .ok () := by
      cases a with
      | lit n =>
        simp only [LocatedBinding.literals, atomLiterals, List.find?_cons, List.find?_nil,
          isBadLit] at hgood
        cases hr : IntTy.u8.inRange n
        · simp [hr] at hgood
        · simp [Slice0.Atom.toCore, requireExprType, inferExprType, inferAtomType, hr,
            Except.mapError, Bind.bind, Except.bind]
      | var v =>
        obtain ⟨entry, hlook, hmem⟩ := lookup_of_mem_keys Γ hbound
        obtain ⟨hty, _⟩ := hΓ v entry hmem
        simp [Slice0.Atom.toCore, requireExprType, inferExprType, inferAtomType, Ctx.tys,
          lookup_map_eq, hlook, hty, Except.mapError, Bind.bind, Except.bind]
    obtain ⟨Γ₁, huse, hΓ₁, hkeys₁⟩ := useAtom_slice0 hΓ hbound
    let Γ' : Ctx := (x, ⟨.scalar (.int .u8), true, false, knownExpr Γ (.atom a.toCore),
      knownFields Γ (.atom a.toCore)⟩) :: Γ₁
    refine ⟨Γ', ?_, ?_, by simp [Γ', hkeys₁], Or.inl ?_⟩
    · simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
        hreq, Expr.atoms, readAtoms, huse, ArithmeticPolicy.permits, Bind.bind, Except.bind, Γ']
    · intro y entry hentry
      rcases List.mem_cons.mp hentry with hEq | hrest
      · cases hEq; exact ⟨rfl, rfl⟩
      · exact hΓ₁ y entry hrest
    · simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
        hreq, Expr.atoms, readAtoms, huse, ArithmeticPolicy.permits, admitted, Bind.bind, Except.bind, Γ']
  | add l r =>
    obtain ⟨ls, rs⟩ := opSpans
    simp only [LocatedBinding.literals, find?_append_eq] at hgood
    cases hlGood : (atomLiterals l ls).find? isBadLit with
    | some _ => rw [hlGood] at hgood; cases hgood
    | none =>
      rw [hlGood] at hgood
      have hlOk := inferAddOperand_valid hΓ hbound.1 hlGood
      have hrOk := inferAddOperand_valid hΓ hbound.2 hgood
      have hreq : requireExprType [] Γ.tys (.scalar (.int .u8)) (.add l.toCore r.toCore) = .ok () := by
        simp [requireExprType, inferExprType, hlOk, hrOk, Except.mapError, Bind.bind, Except.bind]
      obtain ⟨Γ₁, huse₁, hΓ₁, hkeys₁⟩ := useAtom_slice0 hΓ hbound.1
      obtain ⟨Γ₂, huse₂, hΓ₂, hkeys₂⟩ := useAtom_slice0 hΓ₁ (hkeys₁ ▸ hbound.2)
      let Γ' : Ctx := (x, ⟨.scalar (.int .u8), true, false, knownExpr Γ (.add l.toCore r.toCore),
        knownFields Γ (.add l.toCore r.toCore)⟩) :: Γ₂
      refine ⟨Γ', ?_, ?_, by simp [Γ', hkeys₂, hkeys₁], ?_⟩
      · simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
          hreq, Expr.atoms, readAtoms, huse₁, huse₂, ArithmeticPolicy.permits, Bind.bind, Except.bind, Γ']
      · intro y entry hentry
        rcases List.mem_cons.mp hentry with hEq | hrest
        · cases hEq; exact ⟨rfl, rfl⟩
        · exact hΓ₂ y entry hrest
      · cases hadm : admitted Γ (.add l.toCore r.toCore)
        · right
          simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
            hreq, Expr.atoms, readAtoms, huse₁, huse₂, ArithmeticPolicy.permits, hadm, Bind.bind, Except.bind]
        · left
          simp [Slice0.Stmt.toCore, Slice0.Expr.toCore, checkStmtWith, hf, checkStmtExprWith,
            hreq, Expr.atoms, readAtoms, huse₁, huse₂, ArithmeticPolicy.permits, hadm, Bind.bind, Except.bind, Γ']

private theorem checkCoreBody_first_bad_literal (bs : List LocatedBinding) (ret : Slice0.Atom)
    (resultSpan : Surface0.Span) (Γ : Ctx) (pos : Nat) {n : Nat} {span : Surface0.Span}
    (hΓ : Slice0Ctx Γ) (hwf : BindingsWellScoped (List.map Prod.fst Γ) bs)
    (hbad : (bs.flatMap LocatedBinding.literals ++ atomLiterals ret resultSpan).find? isBadLit = some (n, span)) :
    ∃ k slot reason, k ≤ bs.length ∧
      checkCoreBodyWith .runtime [] Γ pos (bs.map (Slice0.Stmt.toCore ∘ LocatedBinding.statement)) (.ret ret.toCore) =
        .error (.atPosition (pos + k) (.operand slot) reason) ∧
      (CoreContext.slice0.rule (.atPosition (pos + k) (.operand slot) reason)).val =
        ⟨``Slice0Rules.LiteralTyped, 1⟩ ∧
      (∀ x, reason ≠ .unusedBinding x ∧ reason ≠ .liveLinearBinding x) ∧
      (if k = bs.length then [(ret.toCore, resultSpan)]
        else (bs[k]?.map LocatedBinding.readSpans).getD [])[slot]? = some (.int .u8 n, span) ∧
      (checkCoreBodyWith .static [] Γ pos (bs.map (Slice0.Stmt.toCore ∘ LocatedBinding.statement)) (.ret ret.toCore) =
          .error (.atPosition (pos + k) (.operand slot) reason) ∨
        ∃ j < bs.length,
          checkCoreBodyWith .static [] Γ pos (bs.map (Slice0.Stmt.toCore ∘ LocatedBinding.statement)) (.ret ret.toCore) =
            .error (.atPosition (pos + j) .operation .additionOverflowUnproven) ∧
          ((bs.take (j + 1)).flatMap LocatedBinding.literals).find? isBadLit = none) := by
  induction bs generalizing Γ pos with
  | nil =>
    simp only [List.flatMap_nil, List.nil_append] at hbad
    cases ret with
    | var v => simp [atomLiterals] at hbad
    | lit m =>
      simp only [atomLiterals, List.find?_cons, List.find?_nil, isBadLit] at hbad
      cases hr : IntTy.u8.inRange m
      · simp only [hr, Bool.not_false, Option.some.injEq, Prod.mk.injEq] at hbad
        obtain ⟨rfl, rfl⟩ := hbad
        refine ⟨0, 0, .literalOutOfRange .u8 m, Nat.le_refl 0, ?_, rfl,
          (fun _ => ⟨(fun h => by cases h), (fun h => by cases h)⟩), ?_, Or.inl ?_⟩
        · simp [checkCoreBodyWith, checkEnd, requireExprType, inferExprType, inferAtomType,
            Slice0.Atom.toCore, hr, Except.mapError, Bind.bind, Except.bind]
        · simp [Slice0.Atom.toCore]
        · simp [checkCoreBodyWith, checkEnd, requireExprType, inferExprType, inferAtomType,
            Slice0.Atom.toCore, hr, Except.mapError, Bind.bind, Except.bind]
      · simp [hr] at hbad
  | cons b rest ih =>
    obtain ⟨hfresh, hbound, hrestWf⟩ := hwf
    rw [List.flatMap_cons, List.append_assoc, find?_append_eq] at hbad
    cases hbBad : b.literals.find? isBadLit with
    | some pair =>
      rw [hbBad] at hbad
      cases hbad
      obtain ⟨slot, reason, hchk, hreads, hrule, hnun⟩ :=
        checkStmt_bad_literal hΓ hfresh hbound hbBad
      refine ⟨0, slot, reason, Nat.zero_le _, ?_, hrule _, hnun, ?_, Or.inl ?_⟩
      · simp [checkCoreBodyWith, hchk .runtime]
      · simp [hreads]
      · simp [checkCoreBodyWith, hchk .static]
    | none =>
      rw [hbBad] at hbad
      obtain ⟨Γ', hrunStmt, hΓ', hkeys', hstaticStmt⟩ :=
        checkStmt_good_literals hΓ hfresh hbound hbBad
      obtain ⟨k, slot, reason, hk, hrunRest, hrule, hnun, hreads, hstaticRest⟩ :=
        ih Γ' (pos + 1) hΓ' (hkeys' ▸ hrestWf) hbad
      refine ⟨k + 1, slot, reason, Nat.succ_le_succ hk, ?_, ?_, hnun, ?_, ?_⟩
      · simp only [List.map_cons, Function.comp_apply, checkCoreBodyWith, hrunStmt, hrunRest,
          Nat.add_assoc, Nat.add_comm 1 k]
      · simpa only [Nat.add_assoc, Nat.add_comm 1 k] using hrule
      · simpa [Nat.succ_eq_add_one] using hreads
      · rcases hstaticStmt with hstOk | hstOv
        · rcases hstaticRest with hstSame | ⟨j, hj, hstOvRest, hprefix⟩
          · left
            simp only [List.map_cons, Function.comp_apply, checkCoreBodyWith, hstOk, hstSame,
              Nat.add_assoc, Nat.add_comm 1 k]
          · right
            refine ⟨j + 1, Nat.succ_lt_succ hj, ?_, ?_⟩
            · simp only [List.map_cons, Function.comp_apply, checkCoreBodyWith, hstOk, hstOvRest,
                Nat.add_assoc, Nat.add_comm 1 j]
            · simp only [List.take_succ_cons, List.flatMap_cons, find?_append_eq, hbBad, hprefix]
        · right
          refine ⟨0, Nat.zero_lt_succ _, ?_, ?_⟩
          · simp [checkCoreBodyWith, hstOv]
          · simp [hbBad]

end SurfacePreparation

private theorem mapSiblingKeys_length {α β : Type} (kind : ConstructKind) (name : α → ConstructName)
    (emit : α → FunctionRelativeKey → β) (preceding : List KeyConstruct) (items : List α) :
    (KeyConstruct.mapSiblingKeys kind name emit preceding items).length = items.length := by
  induction items generalizing preceding with
  | nil => rfl
  | cons _ rest ih => simp [KeyConstruct.mapSiblingKeys, ih]

theorem originAt_isSome_early (p : EarlyProgram) {k : Nat} (hk : k ≤ p.bindings.length) :
    ∃ origin, (AdmissionView.zero p).originAt k = some origin := by
  unfold AdmissionView.originAt
  have hlen : (AdmissionView.zero p).located.bindings.length = p.bindings.length := by
    simp [AdmissionView.located]
  rw [hlen]
  by_cases hEq : k = p.bindings.length
  · simp [hEq]
  · have hlt : k < (AdmissionView.zero p).located.bindingOrigins.length := by
      simp only [AdmissionView.located, StraightProgram.bindingOrigins, mapSiblingKeys_length,
        List.length_zipIdx, List.length_map]
      omega
    simp only [hEq, ↓reduceIte, List.getElem?_eq_getElem hlt, Option.map_some]
    exact ⟨_, rfl⟩

theorem SurfacePreparation.prepareSurface0_checkProgramWith_first_bad_literal
    (ast : Surface0.Program) (purpose : SurfacePreparation.Purpose) {p : EarlyProgram}
    {n : Nat} {span : Surface0.Span}
    (prepared : SurfacePreparation.prepareSurface0 ast purpose = .ok p)
    (firstBad : (SurfacePreparation.programLiterals ast).find?
      (fun lit => !IntTy.u8.inRange lit.1) = some (n, span)) :
    ∃ reason,
      checkProgramWith .runtime (AdmissionView.zero p).program = .error reason ∧
      (AdmissionView.zero p).render reason = some (.core .slice0 (surfaceFileSpan span) [] reason) ∧
      (RefusalCause.core .slice0 (surfaceFileSpan span) [] reason).rule = ⟨``Slice0Rules.LiteralTyped, 1⟩ ∧
      (checkProgramWith .static (AdmissionView.zero p).program = .error reason ∨
        ∃ j < p.bindings.length,
          checkProgramWith .static (AdmissionView.zero p).program =
            .error (.atPosition j .operation .additionOverflowUnproven) ∧
          ((p.bindings.take (j + 1)).flatMap LocatedBinding.literals).find?
            (fun lit => !IntTy.u8.inRange lit.1) = none) := by
  obtain ⟨hwf, _, hlits⟩ := SurfacePreparation.prepareSurface0_spec ast purpose prepared
  rw [← hlits] at firstBad
  obtain ⟨k, slot, reason, hk, hrun, hrule, hnun, hreads, hstatic⟩ :=
    SurfacePreparation.checkCoreBody_first_bad_literal p.bindings p.ret p.resultSpan [] 0
      (fun _ _ hm => nomatch hm) hwf firstBad
  have hprog : (AdmissionView.zero p).program =
      ⟨[], p.bindings.map (Slice0.Stmt.toCore ∘ LocatedBinding.statement), .ret p.ret.toCore⟩ := by
    simp [AdmissionView.program, Slice0.toCore, EarlyProgram.eraseLocations, List.map_map]
  have hcheckRun : checkProgramWith .runtime (AdmissionView.zero p).program =
      .error (.atPosition k (.operand slot) reason) := by
    rw [hprog]
    simpa [checkProgramWith] using hrun
  have hrender : (AdmissionView.zero p).render (.atPosition k (.operand slot) reason) =
      some (.core .slice0 (surfaceFileSpan span) [] (.atPosition k (.operand slot) reason)) := by
    have hlocate : (AdmissionView.zero p).located.locate
        (primaryOccurrence (.atPosition k (.operand slot) reason)) = some span := by
      simp only [primaryOccurrence, occurrenceAt, StraightProgram.locate, AdmissionView.zero_readsAt,
        hreads, Option.map_some]
    have hrel : relatedOccurrences (.atPosition k (.operand slot) reason) = [] := by
      cases reason with
      | unusedBinding x => exact False.elim ((hnun x).1 rfl)
      | liveLinearBinding x => exact False.elim ((hnun x).2 rfl)
      | _ => rfl
    simp only [AdmissionView.render_eq, hlocate, hrel]
    rfl
  refine ⟨.atPosition k (.operand slot) reason, hcheckRun, hrender,
    by simpa [RefusalCause.rule, RefusalCause.citation] using hrule, ?_⟩
  rcases hstatic with hsame | ⟨j, hj, hov, hprefix⟩
  · left
    rw [hprog]
    simpa [checkProgramWith] using hsame
  · right
    refine ⟨j, hj, ?_, hprefix⟩
    rw [hprog]
    simpa [checkProgramWith] using hov

def AdmissionView.failure (v : AdmissionView) (reason : Admission.Refusal) : AdmissionFailure :=
  match v.render reason with
  | some cause => .refused cause
  | none => .missingLocation reason

def CoreInput.StaticRefuses {language} (input : CoreInput language) (failure : RefusalCause) : Prop :=
  ¬ input.UncheckedWF ∧ ∃ (v : AdmissionView) (reason : Admission.Refusal), v.Represents input ∧
    checkProgramWith .runtime v.program = .error reason ∧ v.render reason = some failure

def CoreInput.CheckerRefuses {language} (input : CoreInput language) (failure : RefusalCause) : Prop :=
  ¬ input.Accepted ∧ ∃ (v : AdmissionView) (reason : Admission.Refusal), v.Represents input ∧
    checkProgram v.program = .error reason ∧ v.render reason = some failure

/-- Located source before name resolution. The slice determines its syntax.
No diagnostic can be supplied on this handoff. -/
inductive SourceForm : Slice → Type where
  | zero (program : ConcreteSpec.Surface0.Program) : SourceForm slice0
  | one (program : ConcreteSpec.Surface1.SourceProgram) : SourceForm sliceOne

inductive AdmissionInput (language : CoreLanguage) where
  | core (input : CoreInput language)
  | pending {slice : Slice} (project : Project) (source : SourceForm slice)
      (instanceEq : language = sliceLanguage slice)

def AdmissionInput.slice {language} : AdmissionInput language → Slice
  | .core input => input.slice
  | .pending (slice := s) .. => s

private def AdmissionView.packPreparedWithWork (view : AdmissionView) (covered : view.located.KeysCovered) :
    WorkM (PackedBody view.located) :=
  view.locatedWithWork.attach.bind fun ⟨located, projected⟩ =>
    view.buildPackedVars.attach.bind fun ⟨vars, built⟩ =>
      have same : view.located = located := view.locatedWithWork_result.symm.trans projected
      have size : vars.keys.size = located.bindings.length :=
        built ▸ same ▸ view.buildPackedVars_size
      (located.packDense (same ▸ covered) vars size).bind fun packed =>
        pure (same.symm ▸ packed)

private theorem AdmissionView.packPreparedWithWork_bound (view : AdmissionView)
    (covered : view.located.KeysCovered) :
    (view.packPreparedWithWork covered).cost ≤ 13 * view.located.bindings.length + 1 := by
  have location := view.locatedWithWork_work_le
  have allocation : view.buildPackedVars.cost ≤ 3 * view.located.bindings.length := by
    cases view <;> simpa [buildPackedVars, located] using PackedVars.build_budget _
  have packed (located : StraightProgram) (same : view.located = located) :
      (located.packDense (same ▸ covered) view.buildPackedVars.result
        (same ▸ view.buildPackedVars_size)).cost ≤ 5 * view.located.bindings.length + 1 := by
    subst located
    exact view.located.packDense_cost covered view.buildPackedVars.result view.buildPackedVars_size
  have total := packed _ view.locatedWithWork_result.symm
  change view.locatedWithWork.cost + (view.buildPackedVars.cost + (_ + 0)) ≤ _
  omega

private def packPreparedResult {language : CoreLanguage} {α : Type} (project : Project)
    (viewOf : α → AdmissionView) (compatible : ∀ body, language = sliceLanguage (viewOf body).slice)
    (measured : WorkM (Except RefusalCause α))
    (coverage : ∀ body, measured.result = .ok body → (viewOf body).located.KeysCovered) :
    WorkM (Except RefusalCause (CoreInput language)) :=
  measured.attach.bind fun
    | ⟨.error issue, _⟩ => pure (.error issue)
    | ⟨.ok body, accepted⟩ =>
      let view := viewOf body
      (view.packPreparedWithWork (coverage body accepted)).bind fun keys =>
        pure (.ok ⟨project, view.slice, .straightLine view (compatible body), keys⟩)

private theorem packPreparedResult_result {language : CoreLanguage} {α : Type} (project : Project)
    (viewOf : α → AdmissionView) (compatible : ∀ body, language = sliceLanguage (viewOf body).slice)
    (measured : WorkM (Except RefusalCause α))
    (coverage : ∀ body, measured.result = .ok body → (viewOf body).located.KeysCovered) :
    (packPreparedResult project viewOf compatible measured coverage).result =
      measured.result.map (fun body => CoreInput.ofPrepared project (viewOf body) (compatible body)) := by
  obtain ⟨prepared, spent⟩ := measured
  cases prepared with
  | error => rfl
  | ok body =>
    simp only [packPreparedResult, WorkM.attach, WorkM.bind, WorkM.pure, Pure.pure, CoreInput.ofPrepared, Except.map]
    rw [Subsingleton.elim ((viewOf body).packPreparedWithWork (coverage body rfl)).result
      (viewOf body).located.packRawWithWork.result]

private theorem packPreparedResult_bound {language : CoreLanguage} {α : Type} (project : Project)
    (viewOf : α → AdmissionView) (compatible : ∀ body, language = sliceLanguage (viewOf body).slice)
    (measured : WorkM (Except RefusalCause α))
    (coverage : ∀ body, measured.result = .ok body → (viewOf body).located.KeysCovered)
    (rowCount : Except RefusalCause α → Nat) (refused : ∀ issue, rowCount (.error issue) = 0)
    (counts : ∀ body, (viewOf body).located.bindings.length = rowCount (.ok body)) :
    (packPreparedResult project viewOf compatible measured coverage).cost ≤
      measured.cost + 13 * rowCount measured.result + 1 := by
  obtain ⟨prepared, spent⟩ := measured
  cases prepared with
  | error issue => simp [packPreparedResult, WorkM.attach, WorkM.bind, WorkM.pure, Pure.pure, refused]
  | ok body =>
    have pack := (viewOf body).packPreparedWithWork_bound (coverage body rfl)
    rw [counts] at pack
    simp only [packPreparedResult, WorkM.attach, WorkM.bind, WorkM.pure, Pure.pure]
    omega

private def prepareZeroWithWork {language} (project : Project) (source : Surface0.Program)
    (eq : language = sliceLanguage slice0) : WorkM (Except RefusalCause (CoreInput language)) :=
  packPreparedResult project AdmissionView.zero (fun _ => eq)
    (SurfacePreparation.prepareSurface0Work source)
    (fun _ => SurfacePreparation.prepareSurface0_keysCovered source)

private def prepareOneWithWork {language} (project : Project) (source : Surface1.SourceProgram)
    (eq : language = sliceLanguage sliceOne) : WorkM (Except RefusalCause (CoreInput language)) :=
  packPreparedResult project AdmissionView.one (fun _ => eq)
    (SurfacePreparation.prepareSurface1WithWork source)
    (fun _ => SurfacePreparation.prepareSurface1_keysCovered source)

private def prepareAdmission {language} : AdmissionInput language →
    WorkM (Except RefusalCause (CoreInput language))
  | .core i => pure (.ok i)
  | .pending project (.zero source) eq => prepareZeroWithWork project source eq
  | .pending project (.one source) eq => prepareOneWithWork project source eq

def AdmissionInput.prepareWithWork {language} (input : AdmissionInput language) :
    WorkM (Except RefusalCause (CoreInput language)) :=
  (WorkM.charge 1).bind fun _ => prepareAdmission input

def AdmissionInput.prepare {language} (input : AdmissionInput language)
    (_purpose : SurfacePreparation.Purpose := .admission) : Except RefusalCause (CoreInput language) :=
  input.prepareWithWork.finish

theorem AdmissionInput.prepare_pending_zero {language} (project : Project) (ast : Surface0.Program)
    (eq : language = sliceLanguage slice0) (purpose : SurfacePreparation.Purpose) :
    (AdmissionInput.pending project (.zero ast) eq).prepare purpose =
      match SurfacePreparation.prepareSurface0 ast purpose with
      | .error issue => .error issue
      | .ok body => .ok (CoreInput.ofPrepared project (.zero body) eq) := by
  change (prepareZeroWithWork project ast eq).result =
    match (SurfacePreparation.prepareSurface0Work ast).result with
    | .error issue => .error issue
    | .ok body => .ok (CoreInput.ofPrepared project (.zero body) eq)
  have result := packPreparedResult_result project AdmissionView.zero (fun _ => eq)
    (SurfacePreparation.prepareSurface0Work ast) (fun _ => SurfacePreparation.prepareSurface0_keysCovered ast)
  rw [prepareZeroWithWork, result]
  cases (SurfacePreparation.prepareSurface0Work ast).result <;> rfl

theorem AdmissionInput.prepare_pending_one {language} (project : Project) (src : Surface1.SourceProgram)
    (eq : language = sliceLanguage sliceOne) (purpose : SurfacePreparation.Purpose) :
    (AdmissionInput.pending project (.one src) eq).prepare purpose =
      match SurfacePreparation.prepareSurface1 src purpose with
      | .error issue => .error issue
      | .ok body => .ok (CoreInput.ofPrepared project (.one body) eq) := by
  change (prepareOneWithWork project src eq).result =
    match (SurfacePreparation.prepareSurface1WithWork src).result with
    | .error issue => .error issue
    | .ok body => .ok (CoreInput.ofPrepared project (.one body) eq)
  have result := packPreparedResult_result project AdmissionView.one (fun _ => eq)
    (SurfacePreparation.prepareSurface1WithWork src) (fun _ => SurfacePreparation.prepareSurface1_keysCovered src)
  rw [prepareOneWithWork, result]
  cases (SurfacePreparation.prepareSurface1WithWork src).result <;> rfl

private def source0ExprSize : Surface0.Expr → Nat
  | .integer .. => 1
  | .local name _ => 1 + name.utf8ByteSize
  | .add left right _ => 1 + source0ExprSize left + source0ExprSize right

private def source0StatementSize : Surface0.Statement → Nat
  | .bind binding _ => 1 + binding.name.utf8ByteSize + source0ExprSize binding.rhs
  | .ret value _ => 1 + source0ExprSize value

private def source1ExprSize : Surface1.Expr → Nat
  | .integer .. => 1
  | .local name _ | .move name .. | .construct name .. => 1 + name.utf8ByteSize
  | .add left right _ => 1 + source1ExprSize left + source1ExprSize right

private def annotationSize : Ty → Nat
  | .struct name => name.text.utf8ByteSize
  | _ => 0

private def source1StatementSize : Surface1.Statement → Nat
  | .bind name (.typed ty _) rhs .. => 1 + name.utf8ByteSize + annotationSize ty + source1ExprSize rhs
  | .bind name (.destructure _) rhs .. => 1 + name.utf8ByteSize + source1ExprSize rhs
  | .ret value .. => 1 + source1ExprSize value
  | .call name .. => 1 + name.utf8ByteSize

/-- Preparation reads written identifiers before the Core handoff, where local
spellings no longer contribute to the checker size. Charge those bytes here. -/
def AdmissionInput.preparationWorkSize {language} : AdmissionInput language → Nat
  | .core _ => 1
  | .pending _ (.zero source) _ => 1 + (source.body.map source0StatementSize).sum
  | .pending _ (.one source) _ =>
    1 + (source.body.map source1StatementSize).sum +
      (source.decls.map (fun decl => 1 + decl.name.utf8ByteSize)).sum

private theorem source0Expr_bound (expr : Surface0.Expr) :
    SurfacePreparation.expr0Budget expr ≤ 33 * source0ExprSize expr := by
  induction expr <;> simp only [SurfacePreparation.expr0Budget, source0ExprSize, Nat.mul_add] <;> omega

private theorem source0Body_bound (body : List Surface0.Statement) :
    SurfacePreparation.body0Budget body ≤ 1 + 1200 * (body.map source0StatementSize).sum := by
  induction body with
  | nil => decide
  | cons statement rest ih =>
    cases statement with
    | bind binding span =>
      have rhs := source0Expr_bound binding.rhs
      simp only [SurfacePreparation.body0Budget, SurfacePreparation.declarationReservationWork,
        List.map_cons, List.sum_cons, source0StatementSize, Nat.mul_add]
      omega
    | ret value span =>
      have rhs := source0Expr_bound value
      simp only [SurfacePreparation.body0Budget, List.map_cons, List.sum_cons, source0StatementSize,
        Nat.mul_add]
      omega

private theorem source1Expr_bound (expr : Surface1.Expr) :
    SurfacePreparation.expr1Budget expr ≤ 33 * source1ExprSize expr := by
  induction expr <;> simp only [SurfacePreparation.expr1Budget, source1ExprSize, Nat.mul_add] <;> omega

private theorem source1Statement_bound (statement : Surface1.Statement) :
    6 + SurfacePreparation.bodyStatementBudget statement ≤ 1200 * source1StatementSize statement := by
  cases statement with
  | bind name tail rhs nameSpan rhsSpan span =>
    have rhsCost := source1Expr_bound rhs
    cases tail with
    | destructure =>
      simp only [SurfacePreparation.bodyStatementBudget, source1StatementSize, Nat.mul_add]
      omega
    | typed ty =>
      have annotation : SurfacePreparation.annotationBudget ty ≤ 33 * annotationSize ty + 2 := by
        cases ty <;> simp [SurfacePreparation.annotationBudget, annotationSize]
      simp only [SurfacePreparation.bodyStatementBudget, SurfacePreparation.declarationReservationWork,
        source1StatementSize, Nat.mul_add]
      omega
  | ret value =>
    have rhs := source1Expr_bound value
    simp only [SurfacePreparation.bodyStatementBudget, source1StatementSize, Nat.mul_add]
    omega
  | call =>
    simp only [SurfacePreparation.bodyStatementBudget, source1StatementSize, Nat.mul_add]
    omega

theorem AdmissionInput.prepareWithWork_bound {language} (input : AdmissionInput language) :
    input.prepareWithWork.cost ≤ 18000 * input.preparationWorkSize := by
  cases input with
  | core =>
    change 1 ≤ 18000
    decide
  | pending project source eq =>
    cases source with
    | zero ast =>
      have scan := SurfacePreparation.prepareSurface0_work_le ast
      have body := source0Body_bound ast.body
      have rows := SurfacePreparation.prepareSurface0Work_result_rows ast
      change 1 + (prepareZeroWithWork project ast eq).cost ≤ 18000 * (1 + (ast.body.map source0StatementSize).sum)
      have packed : (prepareZeroWithWork project ast eq).cost ≤
          (SurfacePreparation.prepareSurface0Work ast).cost +
            13 * SurfacePreparation.earlyResultRows (SurfacePreparation.prepareSurface0Work ast).result + 1 :=
        packPreparedResult_bound project AdmissionView.zero (fun _ => eq)
          (SurfacePreparation.prepareSurface0Work ast) (fun _ => SurfacePreparation.prepareSurface0_keysCovered ast)
          SurfacePreparation.earlyResultRows (fun _ => rfl)
          (fun _ => by simp [AdmissionView.located, SurfacePreparation.earlyResultRows])
      omega

    | one src =>
      have scan := SurfacePreparation.prepareSurface1_work_le src
      have body (rows : List Surface1.Statement) :
          6 * rows.length + (rows.map SurfacePreparation.bodyStatementBudget).sum ≤
            1200 * (rows.map source1StatementSize).sum := by
        induction rows with
        | nil => decide
        | cons row rest ih =>
          have rowCost := source1Statement_bound row
          simp only [List.length_cons, List.map_cons, List.sum_cons, Nat.mul_add]
          omega
      have declarations (rows : List Surface1.Decl) :
          (rows.map (fun d => 49 * d.name.utf8ByteSize + 4 + SurfacePreparation.declarationReservationWork)).sum +
            2 * rows.length ≤ 1200 * (rows.map (fun decl => 1 + decl.name.utf8ByteSize)).sum := by
        induction rows with
        | nil => decide
        | cons row rest ih =>
          simp only [List.length_cons, List.map_cons, List.sum_cons, Nat.mul_add]
          unfold SurfacePreparation.declarationReservationWork at ih ⊢
          omega
      have bodyCost := body src.body
      have declarationCost := declarations src.decls
      have rows := SurfacePreparation.prepareSurface1WithWork_result_rows src
      change 1 + (prepareOneWithWork project src eq).cost ≤ 18000 * (1 + (src.body.map source1StatementSize).sum +
          (src.decls.map (fun decl => 1 + decl.name.utf8ByteSize)).sum)
      have packed : (prepareOneWithWork project src eq).cost ≤
          (SurfacePreparation.prepareSurface1WithWork src).cost +
            13 * SurfacePreparation.straightResultRows (SurfacePreparation.prepareSurface1WithWork src).result + 1 :=
        packPreparedResult_bound project AdmissionView.one (fun _ => eq)
          (SurfacePreparation.prepareSurface1WithWork src) (fun _ => SurfacePreparation.prepareSurface1_keysCovered src)
          SurfacePreparation.straightResultRows (fun _ => rfl)
          (fun _ => by simp [AdmissionView.located, SurfacePreparation.straightResultRows])
      omega

theorem AdmissionInput.preparedSlice {language} (input : AdmissionInput language)
    {purpose output} (h : input.prepare purpose = .ok output) : output.slice = input.slice := by
  cases input with
  | core i => cases h; rfl
  | pending project source eq =>
    cases source with
    | zero ast =>
      rw [prepare_pending_zero] at h
      split at h <;> cases h
      rfl
    | one src =>
      rw [prepare_pending_one] at h
      split at h <;> cases h
      rfl

/-- Surface preparation constructs the canonical early fragment in either mode.
This holds independently of source locations and parser readiness. -/
theorem AdmissionInput.pending_inFragment {language slice} (project : Project)
    (source : SourceForm slice) (eq : language = sliceLanguage slice) {purpose output}
    (prepared : (AdmissionInput.pending project source eq).prepare purpose = .ok output) :
    output.InFragment := by
  cases source with
  | zero ast =>
    rw [prepare_pending_zero] at prepared
    split at prepared
    · contradiction
    · cases prepared
      exact ⟨_, rfl, eq, rfl⟩
  | one src =>
    rw [prepare_pending_one] at prepared
    split at prepared
    · contradiction
    · cases prepared
      exact ⟨_, rfl, eq, rfl⟩

def AdmissionInput.Ready {language} (input : AdmissionInput language) (slice : Slice) : Prop :=
  input.slice = slice ∧ match input with
    | .core i => i.WF ∧ i.InFragment
    | pending@(.pending project ..) => ∀ purpose, match pending.prepare purpose with
      | .ok prepared => prepared.WF
      | .error refusal =>
        (∃ span, refusal.primary.Binds project span) ∧
        ∀ related ∈ refusal.related, ∃ span, related.2.Binds project span

theorem AdmissionInput.Ready.prepared {language slice purpose output} {input : AdmissionInput language}
    (ready : input.Ready slice) (ran : input.prepare purpose = .ok output) :
    output.WF ∧ output.InFragment := by
  cases input with
  | core i => cases ran; exact ready.2
  | pending project source eq =>
    have locations := ready.2 purpose
    rw [ran] at locations
    exact ⟨locations, pending_inFragment project source eq ran⟩

/-- The refusal Slice 1 admission owes a source. Preparation precedes Core: the first failing
written preparation check (`SurfacePreparation.preparationChecks`), else the earliest Core refusal
of the prepared program (`CoreRefused`, the declarative specification of `Spec/Slice1Refusal.lean`)
rendered at its typed selectors, which fixes the rule's kind and revision, the primary span and
every labelled related span. -/
def FirstApplicableRefusal (src : Surface1.SourceProgram) (r : RefusalCause)
    (policy : ArithmeticPolicy := .static) : Prop :=
  SurfacePreparation.firstRefusal (SurfacePreparation.preparationChecks src) = some r ∨
    ∃ p reason, SurfacePreparation.prepareSurface1 src = .ok p ∧
      CoreRefused policy (AdmissionView.one p).program reason ∧
      (AdmissionView.one p).RefusalAt reason r

def AdmissionInput.CheckerRefuses {language} (input : AdmissionInput language) (r : RefusalCause) : Prop :=
  match input.prepare with
  | .error canonical => r = canonical
  | .ok prepared => prepared.CheckerRefuses r

def MachineProgram.ConditionsAt {language : CoreLanguage} (payload : MachineProgram language) (site : SiteId)
    (opcode : Opcode) (conditions : List (SafetyCondition language.operands.Ty)) : Prop :=
  ∃ op, (site, op) ∈ payload.operations ∧ (match op with | .abort => False | _ => True) ∧
    language.opcode op = opcode ∧
    conditions = language.safety op

def Discharge.condition {language : CoreLanguage} (d : Discharge language) :
    SafetyCondition language.operands.Ty :=
  ⟨d.obligation.discriminator, d.trap, d.operands⟩

def ValidDischarges {language : CoreLanguage} (input : CoreInput language)
    (discharges : Discharges language) : Prop :=
  input.machineProgram.initial?.isSome = true ∧
  (List.map Prod.fst discharges).Nodup ∧
  (∀ site group, (site, group) ∈ discharges →
    group ≠ [] ∧ (group.map Discharge.obligation).Nodup) ∧
  ∀ (site : SiteId) (d : Discharge language), discharges.Contains site d →
    site = d.operation ∧ d.obligation.site = site ∧ d.obligation.kind = .safety ∧
    (∃ opcode conditions, input.machineProgram.ConditionsAt site opcode conditions ∧ d.condition ∈ conditions) ∧
    (∃ origin, (site, origin) ∈ input.machineProgram.origins ∧ origin.evidenceKey = d.key) ∧
    ∀ state events op, Exec.Steps input.machineProgram.body input.machineProgram.initial events state →
      input.machineProgram.activeOperation state = some (site, op) →
      (∃ label next, Exec.Step input.machineProgram.body state label next) ∧
      (∀ label next, Exec.Step input.machineProgram.body state label next →
        next.ctrl ≠ .trapped d.trap site)

def Admitted.Valid {language : CoreLanguage} (admitted : Admitted language) : Prop :=
  admitted.core.Accepted ∧ ValidDischarges admitted.core admitted.discharges

def Admits {language : CoreLanguage} (input : CoreInput language) (out : Admitted language) : Prop :=
  out.core = input ∧ out.Valid

def AdmissionSound {language : CoreLanguage}
    (check : CoreInput language → Except AdmissionFailure (Discharges language)) : Prop :=
  ∀ input, input.WF → input.InFragment →
    (input.Accepted ↔ ∃ discharges, check input = .ok discharges) ∧
    (∀ discharges, check input = .ok discharges →
      input.UncheckedWF ∧ ValidDischarges input discharges) ∧
    (∀ refusal, check input = .error refusal → ∃ diagnostic, refusal = .refused diagnostic ∧ input.CheckerRefuses diagnostic)

end ConcreteSpec.StageInterface

-- Realize equation lemmas here so importers share the definer’s realization.
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.bindingSites.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.bindingSites.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.trapSites.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.Rhs1.asAtom.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.expr1WithWork.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.prepareSurface1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionInput.CheckerRefuses.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.Rhs1.asAtom._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.Rhs1.asAtom._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.State1.emit.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.annotationUsing._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.annotationUsing._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.body1Using.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.body1Using.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.declsChecked.eq_1

#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.Rhs1.bindTemp.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.Rhs1.expr.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.State1.fresh.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.binder.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionView.execution.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionView.failure.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionView.originAt.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionView.renderWithWork.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionView.slice.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreInput.machineProgram.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreInput.ofPrepared.congr_simp
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreLanguage.emptyStore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreLanguage.hostedResult.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Declarations.emptyLinear.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.MachineProgram.activeOperation.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.MachineProgram.initial.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.MachineProgram.initial?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.ParseRefusal.registeredRule.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Payload.execution.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Slice.val.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.bound.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.destination.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.expression.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.rhs.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.target.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.toCore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightEnd.toCore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightEnd.resultSpan.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.diagnosticSpans.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.Rhs1.operands.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.Rhs1.constructorSpan.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.Rhs1.constructorSpan.eq_2
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.Rhs1.constructorSpan._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.constructs.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.relatedOccurrences.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.primaryOccurrence.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.occurrenceAt.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.relatedOccurrences._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightExpr.integrated.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightExpr.toCore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.decls.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.endingOrigin.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.machineBody.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.owners.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightType.toCore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Terminal.HasPayload.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.TokenStream.parserView.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.TokenValue.fixed.congr_simp
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.TokenValue.kind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyEntry.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyEval.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyEvaluate.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyExpression.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyOperand.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyPermit.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyPermitRead.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyRead.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.slice0.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.sliceLanguage.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.sliceOne.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.stmtOperations.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyOperation._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyOperation._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.bodyChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.bodyChecks.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.declChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.declChecks.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.exprChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.exprChecks.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.firstRefusal.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.preparationChecks.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.refusalOf.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.bodyContext.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.bodyContextWithWork.eq_1

#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.SurfacePreparation.declarationOriginsWithWork.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.MachineProgram.operations.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightEnd.machine.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlySafety.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlySafety._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlySafety._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlySafetyWithWork.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.sliceLanguage._sparseCasesOn_11.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.sliceLanguage._sparseCasesOn_12.else_eq

#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.destinationWidth.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.destinationWidths.eq_1
