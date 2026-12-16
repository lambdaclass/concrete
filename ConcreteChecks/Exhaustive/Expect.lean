import ConcreteChecks.Exhaustive.Programs
import ConcreteSpec.StageGrammar
import ConcreteSpec.Admission.Early
import Concrete.SourceExecution

/-!
# The specification's answer for an enumerated case

`expect` runs the specification's definitions, in the stage order of
docs/decisions.md#decided-2026-11-28-refusal-precedence:

1. the registered slice-0 parser `StageGrammar.sliceParser slice0` (proved sound
   and complete for `Derives`, `sliceParser_ok_derives_iff`), whose refusal
   carries its registered rule and span;
2. the CST decoder `StageGrammar.decodeSurface0`;
3. surface preparation `StageInterface.SurfacePreparation.prepareSurface0`;
4. admission of the case's route: checked admission `Admission.checkInput` (the route
   `concrete build` runs), or the static judgments alone, `CoreInput.checkStatic`
   (`checkStatic_iff`: exactly `CoreInput.UncheckedWF`, the unchecked route's admission);
5. the source execution's observation, `Slice0Source.observe` applied to the final state of
   `Slice0Source.run`: the exit status, or for a trap the status and the exact stderr bytes.

Every step is a `ConcreteSpec` definition except step 5's rendering of a trap.
`Slice0Source.observe` (Concrete/SourceExecution.lean) is the result relation of the source
semantics the end-to-end theorem is stated against (`Slice0Source.Execution`); it maps the
specification's `Slice0Source.sourceResult` (status 134, site, path, line, column) to bytes with
`Concrete.Interfaces.renderTrapLine` (the sealed interface Concrete/Interfaces/Carriers.lean),
the decided line `concrete: trap: <kind> at <path>:<line>:<col> (site <id>)`
(docs/decisions.md#decided-project-runtime-2026-11-06). `ConcreteSpec` itself renders no slice-0
trap line (spec obligation O4 is open for slice 0; only slice 1's `Surface1.abortLine` exists), so
this is the closest specification source; the harness writes no part of the line. Besides
`ConcreteSpec`, `expect` imports only Concrete.SourceExecution, whose imports are the sealed
interfaces `Concrete.Interfaces.Carriers` and `Concrete.Interfaces.Behavior` (and their imports);
it runs no stage of the compiler.

The only step outside the specification is `lex`, which maps the closed spelling
alphabet of `Exhaustive.Programs` to token values. Its spans come from the
specification's `Position.advanceByte`; the parser validates every span against
the bytes (`ParserView.validateCoordinates`) before parsing, and `expect` checks
that the spellings and separators reconstruct the bytes exactly
(`StageInterface.reconstruct`). Values are not re-derived from the
specification's lexical relation `Surface0.Lexes`, which is not executable; digit values use the
specification's `Surface0.positionalValue`.

A run that the specification leaves without a CLI-observable answer (a decoder
gap, a Core refusal without a location, the interpreter stuck, an exit status
outside `u8`) is reported as `gap`, never compared.
-/

namespace Exhaustive

open ConcreteSpec ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

/-- What the specification says the build of a case and the built images must do. -/
inductive Expected where
  /-- The build succeeds; each image exits with `status`, with empty stdout and stderr. -/
  | exit (status : Nat)
  /-- The build succeeds; each image exits with `status`, empty stdout, and exactly `stderr`. -/
  | trap (status : Nat) (stderr : ByteArray)
  /-- The build is refused with exit status 1, citing `rule` at bytes `[start, stop)`, whose first
  byte is at `line` and `col`. -/
  | refuse (rule : String) (start stop line col : Nat)
  /-- The specification gives no comparable answer. -/
  | gap (reason : String)

instance : BEq Expected where
  beq
    | .exit a, .exit b => a == b
    | .trap a e, .trap b f => a == b && e.data == f.data
    | .refuse r a b l c, .refuse r' a' b' l' c' => r == r' && a == a' && b == b' && l == l' && c == c'
    | .gap a, .gap b => a == b
    | _, _ => false

/-- Bytes as text when they are UTF-8, else their size. -/
def text (b : ByteArray) : String := (String.fromUTF8? b).getD s!"<{b.size} non-UTF-8 bytes>"

def Expected.render : Expected → String
  | .exit n => s!"exit {n}"
  | .trap n e => s!"trap {n} {(text e).quote}"
  | .refuse r a b line col => s!"refuse {r} {line}:{col} {a}..{b}"
  | .gap why => s!"gap {why}"

def ruleText (r : RuleId) : String := s!"{r.name}@{r.rev}"

/-- A refusal citing `rule` at `span`. -/
def Expected.refusedAt (rule : RuleId) (span : FileSpan) : Expected :=
  .refuse (ruleText rule) span.startOffset span.endOffset span.line span.col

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
  if cs.length > 2 && cs.take 2 == ['0', 'x'] then
    let digits := (cs.drop 2).map Char.toNat
    unless digits.all fun c => decide (Surface0.BaseDigit .hexadecimal c) do throw s!"not hexadecimal: {s}"
    return .integer (Surface0.positionalValue .hexadecimal digits) .hexadecimal none
  let digits := cs.takeWhile Char.isDigit
  if !digits.isEmpty then
    unless digits == ['0'] || digits.head! != '0' do throw s!"leading zero: {s}"
    let suffix := (cs.drop digits.length).map Char.toNat
    let value := Surface0.positionalValue .decimal (digits.map Char.toNat)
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

/-- The specification's answer for `c`, or a harness failure (`.error`) when `lex` cannot
represent the program. -/
def expect (c : Case) : Except String Expected := do
  let (bytes, tokens) ← lex c.program
  let project := Project.singleton mainSourcePath (SourceText.ofBytes bytes.data.toList)
  let source : Source := ⟨project, ⟨0⟩, slice0⟩
  match ((StageGrammar.sliceParser slice0).run ⟨source, tokens⟩).2 with
  | none => return .gap "parser exhausted"
  | some (.error (.invalidStream span _)) => throw s!"token span rejected at {span.startOffset}"
  | some (.error r) => return .refusedAt r.ruleId r.span
  | some (.ok parsed) =>
    let .inl tree := parsed.tree | return .gap "parser extension"
    let some ast := StageGrammar.decodeSurface0 tree | return .gap "decodeSurface0 none"
    match SurfacePreparation.prepareSurface0 ast with
    | .error c => return .refusedAt c.rule c.primary
    | .ok prepared =>
      let input : CoreInput (sliceLanguage slice0) := CoreInput.ofPrepared project (.zero prepared) rfl
      let admitted := match c.route with
        | .checked => Admission.checkInput input |>.map fun _ => ()
        | .unchecked => input.checkStatic
      match admitted with
      | .error (.refused c) => return .refusedAt c.rule c.primary
      | .error _ => return .gap "admission failure without a located refusal"
      | .ok _ =>
        if let .ok v := Slice0Source.eval ast then
          unless 0 ≤ v ∧ v < 256 do return .gap s!"exit value {v}"
        match Slice0Source.observe (project, ast) (.done (Slice0Source.eval ast)) with
        | some (.returned status stderr) =>
          if stderr.isEmpty then return .exit status.toNat else return .gap "a return that writes stderr"
        | some (.trapped status _ _ stderr) => return .trap status.toNat stderr
        | some _ => return .gap "an observation slice 0 does not produce"
        | none => return .gap "no observation (the interpreter is stuck)"

end Exhaustive
