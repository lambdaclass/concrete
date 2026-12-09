import ConcreteChecks.Exhaustive.Programs
import ConcreteSpec.StageGrammar
import ConcreteSpec.Admission.Early
import ConcreteSpec.Spec.Slice0Observation

/-!
# The specification's answer for an enumerated program

`expect` runs only `ConcreteSpec` definitions, in the stage order of
docs/decisions.md#decided-2026-11-28-refusal-precedence:

1. the registered slice-0 parser `StageGrammar.sliceParser slice0` (proved sound
   and complete for `Derives`, `sliceParser_ok_derives_iff`), whose refusal
   carries its registered rule and span;
2. the CST decoder `StageGrammar.decodeSurface0`;
3. surface preparation `StageInterface.SurfacePreparation.prepareSurface0`;
4. checked admission `Admission.checkInput`, the route `concrete build` runs;
5. the source interpreter `Slice0Source.run`, whose trap position and line come
   from `Slice0Source.sourceResult`'s ingredients (`evalBodyWith`, `trapResult`).

The only step outside the specification is `lex`, which maps the closed spelling
alphabet of `Exhaustive.Programs` to token values. Its spans come from the
specification's `Position.advanceByte`; the parser validates every span against
the bytes (`ParserView.validateCoordinates`) before parsing, and `expect` checks
that the spellings and separators reconstruct the bytes exactly
(`StageInterface.reconstruct`). Values are not re-derived from the
specification's lexical relation `Surface0.Lexes`, which is not executable.

A run that the specification leaves without a CLI-observable answer (a decoder
gap, a Core refusal without a location, the interpreter stuck, an exit status
outside `u8`) is reported as `gap`, never compared.
-/

namespace Exhaustive

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

/-- What the specification says `concrete build` and the built images must do. -/
inductive Expected where
  /-- The build succeeds; each image exits with `status`, with empty stdout and stderr. -/
  | exit (status : Nat)
  /-- The build succeeds; each image exits with 134 and writes exactly `stderr`. -/
  | trap (stderr : String)
  /-- The build is refused with exit status 1, citing `rule` at bytes `[start, stop)`. -/
  | refuse (rule : String) (start stop : Nat)
  /-- The specification gives no comparable answer. -/
  | gap (reason : String)
  deriving BEq, Repr

def Expected.render : Expected → String
  | .exit n => s!"exit {n}"
  | .trap e => s!"trap {e.quote}"
  | .refuse r a b => s!"refuse {r} {a}..{b}"
  | .gap why => s!"gap {why}"

def ruleText (r : RuleId) : String := s!"{r.name}@{r.rev}"

private def intTys : List ConcreteSpec.IntTy := [.i8, .i16, .i32, .i64, .u8, .u16, .u32, .u64]

/-- Token value of one spelling of the closed alphabet. Words and punctuation are
looked up in the specification's tables (`Surface0.wordTokens`, `Surface0.punctuation`). -/
def lexValue (s : String) : Except String TokenValue := do
  let fixed (kind : Terminal) : Except String TokenValue :=
    if h : Terminal.HasPayload kind = false then .ok (.fixed kind h)
    else .error s!"terminal with payload: {s}"
  if let some (_, kind) := Surface0.punctuation.find? (·.1 == s) then return ← fixed kind
  if let some (_, kind) := Surface0.wordTokens.find? (·.1 == s) then return ← fixed kind
  let cs := s.toList
  if cs.length > 2 && cs.take 2 == ['0', 'x'] && (cs.drop 2).all Char.isDigit then
    return .integer (String.ofList (cs.drop 2)).toNat! .hexadecimal none
  let digits := cs.takeWhile Char.isDigit
  if !digits.isEmpty then
    unless digits == ['0'] || digits.head! != '0' do throw s!"leading zero: {s}"
    let suffix := (cs.drop digits.length).map Char.toNat
    let value := (String.ofList digits).toNat!
    if suffix.isEmpty then return .integer value .decimal none
    match intTys.find? (Surface0.intTySpelling · == suffix) with
    | some ty => return .integer value .decimal (some ty)
    | none => throw s!"unknown suffix: {s}"
  if cs.all (fun c => c.isAlphanum || c == '_') && !(cs.head?.any Char.isDigit) then
    return .name s
  throw s!"spelling outside the alphabet: {s}"

/-- Located tokens of the rendered program and its retained form. -/
def lex (p : Program) : Except String (ByteArray × Array (Located TokenValue)) := do
  let text := p.text
  let bytes := text.toUTF8
  let mut pos : Position := {}
  let mut tokens : Array (Located TokenValue) := #[]
  let mut retained : Array RetainedToken := #[]
  let mut trivia : Array (Array RawPiece) := #[]
  let mut pending : Array RawPiece := #[]
  let mut i := 0
  let mut toks := p.tokens.toList
  while i < bytes.size do
    let b := bytes[i]!
    if b == 32 || b == 10 then
      let start := pos
      let mut j := i
      while j < bytes.size && (bytes[j]! == 32 || bytes[j]! == 10) do
        pos := pos.advanceByte bytes[j]!.toNat
        j := j + 1
      pending := pending.push ⟨⟨⟨0⟩, start.byte, pos.byte, start.line, start.column⟩,
        bytes.extract i j⟩
      i := j
    else
      let some (t :: rest) := some toks | throw "bytes beyond the token list"
      let spelling := t.toUTF8
      unless bytes.extract i (i + spelling.size) == spelling do throw s!"spelling mismatch at {i}"
      let start := pos
      for k in [0:spelling.size] do pos := pos.advanceByte bytes[i + k]!.toNat
      let span : FileSpan := ⟨⟨0⟩, start.byte, pos.byte, start.line, start.column⟩
      let value ← lexValue t
      tokens := tokens.push ⟨span, value⟩
      retained := retained.push ⟨⟨span, value⟩, spelling⟩
      trivia := trivia.push pending
      pending := #[]
      toks := rest
      i := i + spelling.size
  unless toks.isEmpty do throw "tokens beyond the bytes"
  trivia := trivia.push pending
  unless reconstruct ⟨0⟩ retained trivia == some bytes do throw "tokens do not reconstruct the bytes"
  return (bytes, tokens)

/-- The runtime trap line of the manifest contract (tests/manifest.tsv, `P_trap_site`). -/
def trapLine : Slice0Source.SourceResult → Option String
  | .overflow _ site path line column => some s!"concrete: trap: overflow at {path}:{line}:{column} (site {site})\n"
  | .returned _ => none

/-- The specification's answer, or a harness failure (`.error`) when `lex` cannot
represent the program. -/
def expect (p : Program) : Except String Expected := do
  let (bytes, tokens) ← lex p
  let project := Project.singleton mainSourcePath (SourceText.ofBytes bytes.data.toList)
  let source : Source := ⟨project, ⟨0⟩, slice0⟩
  match ((StageGrammar.sliceParser slice0).run ⟨source, tokens⟩).2 with
  | none => return .gap "parser exhausted"
  | some (.error (.invalidStream span _)) => throw s!"token span rejected at {span.startOffset}"
  | some (.error r) => return .refuse (ruleText r.ruleId) r.span.startOffset r.span.endOffset
  | some (.ok parsed) =>
    let .inl tree := parsed.tree | return .gap "parser extension"
    let some ast := StageGrammar.decodeSurface0 tree | return .gap "decodeSurface0 none"
    match SurfacePreparation.prepareSurface0 ast with
    | .error c => return .refuse (ruleText c.rule) c.primary.startOffset c.primary.endOffset
    | .ok prepared =>
      let input : CoreInput (sliceLanguage slice0) := ⟨project, slice0, .straightLine (.zero prepared) rfl⟩
      match Admission.checkInput input with
      | .error (.refused c) => return .refuse (ruleText c.rule) c.primary.startOffset c.primary.endOffset
      | .error _ => return .gap "admission failure without a located refusal"
      | .ok _ =>
        match Slice0Source.run ast with
        | .ok v =>
          if 0 ≤ v ∧ v < 256 then return .exit v.toNat else return .gap s!"exit value {v}"
        | .error (.stuck _) => return .gap "interpreter stuck"
        | .error (.trap _ span) =>
          let .error (site, _) := Slice0Source.evalBodyWith Prod.mk [] 0 ast.body
            | return .gap "trap without a position"
          match (Slice0Source.trapResult project site span).bind trapLine with
          | some line => return .trap line
          | none => return .gap "trap outside the project"

end Exhaustive
