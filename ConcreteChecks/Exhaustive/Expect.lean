import ConcreteChecks.Exhaustive.Outcome
import ConcreteChecks.Exhaustive.Lexical
import ConcreteSpec.StageGrammar
import ConcreteSpec.Admission.Early
import ConcreteSpec.Spec.Slice0Observation
import Concrete.Refusal

/-!
# The specification's answer for a slice-0 program

`evaluate` runs the specification's definitions on a file's located tokens, in the stage order of
docs/decisions.md#decided-2026-11-28-refusal-precedence:

1. the registered slice-0 parser `StageGrammar.sliceParser slice0` (proved sound
   and complete for `Derives`, `sliceParser_ok_derives_iff`), whose refusal
   carries its registered rule, its span and, for an unsupported form, the least slice that derives
   the program;
2. the CST decoder `StageGrammar.decodeSurface0`;
3. surface preparation `StageInterface.SurfacePreparation.prepareSurface0`;
4. admission of the route: checked admission `Admission.checkInput` (the route
   `concrete build` runs), or the static judgments alone, `CoreInput.checkStatic`
   (`checkStatic_iff`: exactly `CoreInput.UncheckedWF`, the unchecked route's admission);
5. the source evaluator `Slice0Source.eval`, which gives the value, or the first trap with the slot
   and the operator span its transition stamped, and the hosted observation of that final state,
   `Slice0Source.observe`: the exit status and the exact stderr bytes.

Steps 1 to 5 are `ConcreteSpec` definitions, the trap line included: `Slice0Source.observe` projects
the terminal with `Transition.projectObservation`, which renders it with `Transition.renderTrapLine`,
the decided line `concrete: trap: <kind> at <path>:<line>:<col> (site <id>)`
(docs/decisions.md#decided-project-runtime-2026-11-06). The end-to-end theorem is stated against the
same function (`Slice0Source.Execution`, Concrete/SourceExecution.lean).

The specification's lexical rules are relations, so the tokens come from one of two readers:

* `expect`, for an enumerated case, uses `lex`, which maps the closed spelling alphabet of
  `Exhaustive.Programs` to token values. Its spans come from the specification's
  `Position.advanceByte`; the parser validates every span against the bytes
  (`ParserView.validateCoordinates`) before parsing, and `lex` checks that the spellings and
  separators reconstruct the bytes exactly (`StageInterface.reconstruct`). Digit values use the
  specification's `Surface0.positionalValue`.
* `specification`, for the bytes of any file, uses `Exhaustive.lexical`. That runs the compiler's
  scanner, and only what `lexical_correct` proves about the scanner's answer is used. It is the one
  stage of the compiler that either reader runs.

A run that the specification leaves without a CLI-observable answer (a decoder
gap, a Core refusal without a location, the evaluator stuck, a value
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
  /-- The build is refused at `stage` with exit status 1, citing `rule` at bytes `[start, stop)`, whose
  first byte is at `line` and `col`. -/
  | refuse (stage : Stage) (rule : String) (start stop line col : Nat)
  /-- The specification gives no comparable answer. -/
  | gap (reason : String)

instance : BEq Expected where
  beq
    | .exit a, .exit b => a == b
    | .trap a e, .trap b f => a == b && e.data == f.data
    | .refuse s r a b l c, .refuse s' r' a' b' l' c' => s == s' && r == r' && a == a' && b == b' && l == l' && c == c'
    | .gap a, .gap b => a == b
    | _, _ => false

/-- Bytes as text when they are UTF-8, else their size. -/
def text (b : ByteArray) : String := (String.fromUTF8? b).getD s!"<{b.size} non-UTF-8 bytes>"

def Expected.render : Expected → String
  | .exit n => s!"exit {n}"
  | .trap n e => s!"trap {n} {(text e).quote}"
  | .refuse stage r a b line col => s!"refuse {stage.render} {r} {line}:{col} {a}..{b}"
  | .gap why => s!"gap {why}"

/-- What a build and its images must do for a program with this source result, whose run writes
`stderr`. The value and the trap's operator appear in an image only through the status and `stderr`. -/
def Outcome.expected (stderr : ByteArray) : Outcome → Expected
  | .returns _ exit => .exit exit
  | .traps exit _ => .trap exit stderr
  | .refuses r => .refuse r.stage (ruleText r.rule) r.place.start r.place.stop r.place.line r.place.column

/-- The specification's answer for a file on a route. -/
inductive Answer where
  /-- The source result, and the bytes its run writes to stderr (none unless it traps). -/
  | result (outcome : Outcome) (stderr : ByteArray)
  /-- The specification gives no comparable answer. -/
  | gap (reason : String)

def Answer.expected : Answer → Expected
  | .result outcome stderr => outcome.expected stderr
  | .gap reason => .gap reason

def placeOf (span : FileSpan) : Place := ⟨span.startOffset, span.endOffset, span.line, span.col⟩

private def Answer.refused (stage : Stage) (rule : RuleId) (span : FileSpan)
    (required : Option Nat := none) : Answer :=
  .result (.refuses ⟨stage, rule, placeOf span, required⟩) .empty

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

/-- The specification's answer for the file `bytes` at `path` on `route`, given the file's tokens. An
error is a token whose span is not a place in the file. -/
def evaluate (path : SourcePath) (bytes : ByteArray) (tokens : Array (Located TokenValue))
    (route : Route) : Except String Answer := do
  let project := Project.singleton path (SourceText.ofBytes bytes.data.toList)
  let source : Source := ⟨project, ⟨0⟩, slice0⟩
  match ((StageGrammar.sliceParser slice0).run ⟨source, tokens⟩).2 with
  | none => return .gap "parser exhausted"
  | some (.error (.invalidStream span _)) => throw s!"token span rejected at {span.startOffset}"
  | some (.error r@(.malformed ..)) => return .refused .parse r.ruleId r.span
  | some (.error r@(.unsupported _ _ _ required)) =>
    return .refused .eligibility r.ruleId r.span (some required.n.val)
  | some (.ok parsed) =>
    let .inl tree := parsed.tree | return .gap "parser extension"
    let some ast := StageGrammar.decodeSurface0 tree | return .gap "decodeSurface0 none"
    match SurfacePreparation.prepareSurface0 ast with
    | .error c => return .refused .surface c.rule c.primary
    | .ok prepared =>
      let input : CoreInput (sliceLanguage slice0) := CoreInput.ofPrepared project (.zero prepared) rfl
      let admitted := match route with
        | .checked => Admission.checkInput input |>.map fun _ => ()
        | .unchecked => input.checkStatic
      match admitted with
      | .error (.refused c) => return .refused .core c.rule c.primary
      | .error _ => return .gap "admission failure without a located refusal"
      | .ok _ =>
        let final := Slice0Source.eval ast
        match final, Slice0Source.observe (project, ast) (.done final) with
        | .ok value, some (.returned status stderr) =>
          if stderr.isEmpty then return .result (.returns value.toNat status.toNat) .empty
          else return .gap "a return that writes stderr"
        | .error (slot, .trap .arithmeticOverflow span), some (.trapped status _ _ stderr) =>
          return .result (.traps status.toNat ⟨"arithmeticOverflow", placeOf (surfaceFileSpan span), slot⟩) stderr
        | .ok value, none => return .gap s!"value {value} has no observation"
        | _, none => return .gap "no observation (the evaluator is stuck)"
        | _, some _ => return .gap "an observation slice 0 does not produce"

/-- The specification's answer for `c`, or a harness failure (`.error`) when `lex` cannot
represent the program. -/
def expect (c : Case) : Except String Expected := do
  let (bytes, tokens) ← lex c.program
  return (← evaluate mainSourcePath bytes tokens c.route).expected

/-- The slice-0 source whose one file is `bytes` at the project-relative `path`. -/
def sourceOf (path : String) (bytes : ByteArray) : Except String (SourcePath × Source) := do
  let .ok path := SourcePath.parse (.ofBytes path.toUTF8.data.toList) | throw s!"not a source path: {path.quote}"
  return (path, ⟨Project.singleton path (.ofBytes bytes.data.toList), ⟨0⟩, slice0⟩)

/-- The specification's answer for the bytes of a file at the project-relative `path`. A lexical refusal
cites `Lexed` at its registered revision. An error is a path the specification refuses, or a file
`lexical` cannot decide. -/
def specification (path : String) (bytes : ByteArray) (route : Route) : Except String Answer := do
  let (path, source) ← sourceOf path bytes
  match lexical source with
  | .undetermined => throw "the lexical stage is undetermined (ConcreteChecks/Exhaustive/Lexical.lean, Limits)"
  | .refused encoding span =>
    let some lexed := slice0Rules.find? (·.name == ``Slice0Rules.Lexed) | throw "Lexed is not registered"
    return .refused (if encoding then .encoding else .lex) lexed (surfaceFileSpan span)
  | .tokens tokens => evaluate path bytes tokens.toArray route

/-! ## What the compiler prints for an answer

A refusal is judged by the text the compiler prints (`Concrete.Refusal.renderIn`). The exhaustive
harness judges the stderr of a `concrete build` with these predicates, and the generated corpus
(`scripts/checks/compiler/diff_fuzz`) judges the refusal the registered stages return, rendered the
same way. -/

/-- Whether the line the compiler prints opens as a refusal at `stage` by `rule` at byte `start` does
(`Concrete.Refusal.renderIn`): `encoding` and `lex` cite the same rule and differ only
here. The rule, cited at the end of the line, tells apart the stages that open alike. The entry point's
own message is recognized by the rule's name, at whatever revision `rule` cites. -/
def opensAs (stage : Stage) (rule : String) (start : Nat) (line : String) : Bool :=
  let syntax_ := "SYNTAX: syntax error: "
  let encoding := s!"{syntax_}invalid source at byte "
  match stage with
  | .encoding => line.startsWith s!"{encoding}{start}: "
  | .lex | .parse => line.startsWith syntax_ && !line.startsWith encoding
  | .eligibility => line.startsWith "SLICE-0: not supported in slice 0: "
  | .surface =>
    line.startsWith (if rule.startsWith s!"{``ConcreteSpec.Core.Slice0Rules.EntryName}@" then
      "SLICE-0: expected the entry point 'main' " else "CORE-CHECK: checker refusal: ")
  | .core => line.startsWith "CORE-CHECK: checker refusal: "

/-- Whether `err`, the whole stderr of a build of the file at `path`, is the refusal
`Expected.refuse stage rule start stop line col`: one line, ending in a newline, that opens as a
refusal at `stage` (`opensAs`) and ends with the citation of `rule` at that place. -/
def printsRefusal (stage : Stage) (rule : String) (start stop line col : Nat) (path err : String) : Bool :=
  let cite := s!" [rule {rule}, {path}:{line}:{col}, bytes {start}..{stop}]\n"
  opensAs stage rule start err && err.endsWith cite && (err.splitOn "\n").length == 2

/-- The line the compiler prints when its scanner stops at the first digit past `limit`, at `place`
of the file at `path`, citing `rule`. -/
def scannerLimitLine (limit : Nat) (rule : RuleId) (place : Place) (path : String) : String :=
  s!"RESOURCE: integer digit at byte {place.start} exceeds limit {limit} \
    [rule {ruleText rule}, {path}:{place.line}:{place.column}, bytes {place.start}..{place.stop}]\n"

/-- The line the compiler prints when `backend` (`LCB` or `LLVM`) stops at its limit on `resource`, having
measured `measured`. -/
def backendLimitLine (backend resource : String) (measured limit : Nat) : String :=
  let what := if resource == "ssa-work-ticks" then
      s!"SSA checking: attempted tick {Concrete.groupedDigits measured} exceeds \
        `budgets.ssa-work-ticks` = {Concrete.groupedDigits limit} in `Concrete.toml`"
    else s!"{resource}: {measured} exceeds limit {limit}"
  s!"BACKEND-LIMIT: incomplete ({backend} backend: {what})\n"

end Exhaustive
