import Concrete.Driver.BytesRefines
import Concrete.Parse
import ConcreteChecks.KernelRefl

/-!
Non-vacuity and controls of the slice-0 roots over the bytes `concrete build` reads
(`Concrete.Driver.bytes_refines`).

The positive witness is the production fixture `tests/slice0/answer.con`, its bytes written here
(the front-end fuzzing gate requires them to equal the file's, `answer`), under the path
`tests/slice0/answer.con` and in single-file mode (no `Concrete.toml`); `withManifest` is the same
source with a `Concrete.toml` pinning the supported language-rules version. The kernel evaluates the load (`BuildBytes.load`: path admission, the manifest's
resolution, the single-file project) and the run after the parser; the parser run comes from the
certified sparse engine (`Driver.KernelEval.run_of_sparse`). The byte root then applies to the
exact emitted LCB output of both routes, and the kernel-evaluated source run turns its refinement
into a guarantee about the bytes: every terminating LCB execution returns 42.

The controls each change one byte sequence of the positive witness and go through the same route:

* `withManifest`: a present manifest pinning the supported version. The run succeeds through the
  manifest's resolution, and every terminating LCB execution still returns 42.

* `sum43`: the last source digit `2` becomes `3`. The run succeeds, and the root at those bytes
  makes every terminating LCB execution return 43, so the guarantee is about the bytes read.
* `overlong`: the bytes `C0 AF` (an overlong encoding of `/`) are appended in a line comment. The
  lexer's decoder refuses them with `Lexed@2`'s `overlong` reason at their offset, so no run, and
  no root conclusion, exists.
* `nonAsciiPath`: the path's `a` becomes the byte `E1`. Path admission refuses it with its
  `nonAscii` rule before any byte of the file is read.
* `badPin`: a manifest pinning an unsupported language-rules version. The manifest's resolution
  refuses it at the pin.
-/

namespace ConcreteChecks.StageInterfaces.Slice0Bytes

open Concrete Concrete.Driver Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

abbrev target : Backend.LCB.Target := .x86_64Linux

/-- The production fixture's bytes as `concrete build tests/slice0/answer.con` reads them in
single-file mode. The front-end fuzzing gate (`scripts/checks/compiler/frontend_fuzz.lean`) fails
unless `source` equals the bytes of `tests/slice0/answer.con`. -/
def answer : BuildBytes :=
  ⟨"tests/slice0/answer.con".toUTF8, none, "fn main() -> u8 { return 20 + 22; }\n".toUTF8⟩

/-! ## The route from bytes to a kernel-evaluated run -/

/-- A kernel-evaluated load and sparse run of `bytes` on `route`: the producer's own functions. -/
structure Evaluated (bytes : BuildBytes) (route : Route) where
  loaded : Loaded
  load : bytes.load = .ok loaded
  output : LCBInput (productionProfile .lcb target (ssaWorkOf loaded.resolution.settings)
    (imageStackBytesOf loaded.resolution.settings))
  sparse : KernelEval.runSparse (production (productionProfile .lcb target
    (ssaWorkOf loaded.resolution.settings) (imageStackBytesOf loaded.resolution.settings))) route
      loaded.input.stageSource = some (.ok output)

/-- An evaluated run from the kernel's two evaluations: the load succeeds, and the sparse run on the
loaded input succeeds. -/
def Evaluated.ofSome {bytes : BuildBytes} {route : Route}
    (loaded : bytes.load.toOption.isSome = true)
    (sparse : ((KernelEval.runSparse (production (productionProfile .lcb target
      (ssaWorkOf (bytes.load.toOption.get loaded).resolution.settings)
      (imageStackBytesOf (bytes.load.toOption.get loaded).resolution.settings))) route
        (bytes.load.toOption.get loaded).input.stageSource).bind (·.toOption)).isSome = true) :
    Evaluated bytes route :=
  ⟨_, ConcreteChecks.except_ok_of_isSome loaded, _, ConcreteChecks.option_ok_of_isSome sparse⟩

/-- The evaluated run is the run on the bytes. -/
theorem Evaluated.ran {bytes : BuildBytes} {route : Route} (e : Evaluated bytes route) :
    bytes.run .lcb route target = .ok ⟨e.loaded.resolution, e.output⟩ :=
  BuildBytes.run_of_load e.load (KernelEval.run_of_sparse e.sparse)

/-- The program the sparse engine's parse tree of an evaluated run decodes to. -/
def Evaluated.program? {bytes : BuildBytes} {route : Route} (e : Evaluated bytes route) :
    Option ConcreteSpec.Surface0.Program := do
  let stream ← (Concrete.Lex.lexStream e.loaded.input.stageSource).toOption
  let ast ← (Parse.KernelEval.runEarlySparse stream.parserView).2.bind (·.toOption)
  match cast (sliceGrammarStartShape slice0) ast.tree with
  | .inl tree => Concrete.Elab.surfaceProgram tree
  | .inr _ => none

/-- Every terminating LCB execution of an evaluated run's output observes what the source
semantics observes of the decoded program: `bytes_refines` names that program, pinned by its exact
lexer and parser runs, and the source semantics is deterministic (`Slice0Source.observes_iff`). -/
theorem Evaluated.observes {bytes : BuildBytes} {route : Route} (e : Evaluated bytes route)
    {program : ConcreteSpec.Surface0.Program} (decoded : e.program? = some program)
    {q} {o : ConcreteSpec.Transition.Observation}
    (reached : (LCBInput.Execution (sliceLanguage slice0).operands.Event
      (e.loaded.input.stageSource.project)).finite e.output q)
    (finished : (LCBInput.Execution (sliceLanguage slice0).operands.Event
      (e.loaded.input.stageSource.project)).result e.output q o) :
    ConcreteSpec.Slice0Source.observe (e.loaded.input.stageSource.project, program)
      (.done (ConcreteSpec.Slice0Source.eval program)) = some o := by
  obtain ⟨path, parsed, _, _, stream, ast, tree, program', lexRun, _, parseRun, _, shape, decoded',
    safe, refinement⟩ := bytes_refines route bytes e.ran
  obtain ⟨path', parsed', _, _, source⟩ := BuildBytes.load_ok e.load
  cases Except.ok.inj (parsed.symm.trans parsed')
  unfold Evaluated.program? at decoded
  rw [source] at decoded reached finished ⊢
  change Concrete.Lex.lexStream (bytes.stageSource path) = .ok stream at lexRun
  change (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream = .ok ast
    at parseRun
  rw [lexRun] at decoded
  dsimp only [Except.toOption, bind, Option.bind] at decoded
  cases sparseParse : (Parse.KernelEval.runEarlySparse stream.parserView).2 with
  | none => rw [sparseParse] at decoded; cases decoded
  | some result =>
    rw [sparseParse] at decoded
    have entry := Parse.KernelEval.parserEntry_run_of_sparse (slice := slice0) sparseParse
    change (parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream =
      result at entry
    rw [parseRun] at entry
    subst entry
    simp only [shape] at decoded
    cases decoded'.symm.trans decoded
    obtain ⟨terminating, _, _⟩ := refinement safe
    obtain ⟨p, sourceReached, sourceFinished, _⟩ := terminating q o reached finished
    exact ConcreteSpec.Slice0Source.observes_iff.mp ⟨p, sourceReached, sourceFinished⟩

/-! ## Positive witness: the production fixture -/

set_option maxRecDepth 8192 in
private theorem answerLoaded : answer.load.toOption.isSome = true := by decide +kernel

set_option maxRecDepth 8192 in
def answerRun (route : Route) : Evaluated answer route :=
  .ofSome answerLoaded (by cases route <;> decide +kernel)

set_option maxRecDepth 8192 in
private theorem answerDecoded (route : Route) : (answerRun route).program?.isSome = true := by
  cases route <;> decide +kernel

def answerProgram (route : Route) : ConcreteSpec.Surface0.Program :=
  (answerRun route).program?.get (answerDecoded route)

set_option maxRecDepth 8192 in
private theorem answerEval (route : Route) :
    ConcreteSpec.Slice0Source.eval (answerProgram route) = .ok 42 := by
  cases route <;> decide +kernel

/-- **The byte root on the production fixture.** Every terminating LCB execution of either route's
output from the fixture's bytes returns 42 with empty stderr (`bytes_refines` through
`Evaluated.observes`). -/
theorem answerReturns42 (route : Route) {q} {o : ConcreteSpec.Transition.Observation}
    (reached : (LCBInput.Execution (sliceLanguage slice0).operands.Event
      ((answerRun route).loaded.input.stageSource.project)).finite (answerRun route).output q)
    (finished : (LCBInput.Execution (sliceLanguage slice0).operands.Event
      ((answerRun route).loaded.input.stageSource.project)).result (answerRun route).output q o) :
    o = .returned 42 ByteArray.empty := by
  have observed := (answerRun route).observes (Option.some_get (answerDecoded route)).symm
    reached finished
  change _ = some o at observed
  rw [show ConcreteSpec.Slice0Source.eval ((answerRun route).program?.get (answerDecoded route)) =
    .ok 42 from answerEval route] at observed
  change some (.returned 42 ByteArray.empty) = some o at observed
  exact (Option.some.inj observed).symm

/-- The fixture with a `Concrete.toml` pinning the supported language-rules version. -/
def withManifest : BuildBytes :=
  { answer with manifest := some "language-rules-version = \"0.1\"\n".toUTF8 }

set_option maxRecDepth 8192 in
private theorem withManifestLoaded : withManifest.load.toOption.isSome = true := by decide +kernel

set_option maxRecDepth 8192 in
def withManifestRun : Evaluated withManifest .checked := .ofSome withManifestLoaded (by decide +kernel)

-- The run resolved a present manifest: its identity is the manifest's digest, not `absent`.
set_option maxRecDepth 8192 in
example : (withManifestRun.loaded.resolution.identity matches .absent) = false := by decide +kernel

set_option maxRecDepth 8192 in
private theorem withManifestDecoded : withManifestRun.program?.isSome = true := by decide +kernel

set_option maxRecDepth 8192 in
private theorem withManifestEval :
    ConcreteSpec.Slice0Source.eval (withManifestRun.program?.get withManifestDecoded) = .ok 42 := by
  decide +kernel

/-- **The byte root through a present manifest.** Every terminating LCB execution of the checked
route's output from the fixture's bytes and a manifest pinning the supported version returns 42. -/
theorem withManifestReturns42 {q} {o : ConcreteSpec.Transition.Observation}
    (reached : (LCBInput.Execution (sliceLanguage slice0).operands.Event
      (withManifestRun.loaded.input.stageSource.project)).finite withManifestRun.output q)
    (finished : (LCBInput.Execution (sliceLanguage slice0).operands.Event
      (withManifestRun.loaded.input.stageSource.project)).result withManifestRun.output q o) :
    o = .returned 42 ByteArray.empty := by
  have observed := withManifestRun.observes (Option.some_get withManifestDecoded).symm reached finished
  rw [withManifestEval] at observed
  change some (.returned 42 ByteArray.empty) = some o at observed
  exact (Option.some.inj observed).symm

/-! ## Controls: one changed byte sequence each -/

/-- The fixture with its last digit changed from `2` to `3`. -/
def sum43 : BuildBytes := { answer with source := "fn main() -> u8 { return 20 + 23; }\n".toUTF8 }

set_option maxRecDepth 8192 in
private theorem sum43Loaded : sum43.load.toOption.isSome = true := by decide +kernel

set_option maxRecDepth 8192 in
def sum43Run : Evaluated sum43 .checked := .ofSome sum43Loaded (by decide +kernel)

set_option maxRecDepth 8192 in
private theorem sum43Decoded : sum43Run.program?.isSome = true := by decide +kernel

set_option maxRecDepth 8192 in
private theorem sum43Eval :
    ConcreteSpec.Slice0Source.eval (sum43Run.program?.get sum43Decoded) = .ok 43 := by
  decide +kernel

/-- **The changed byte changes the guarantee.** Every terminating execution of the output built
from `sum43`'s bytes returns 43, so the root's conclusion is about the bytes read. -/
theorem sum43Returns43 {q} {o : ConcreteSpec.Transition.Observation}
    (reached : (LCBInput.Execution (sliceLanguage slice0).operands.Event
      (sum43Run.loaded.input.stageSource.project)).finite sum43Run.output q)
    (finished : (LCBInput.Execution (sliceLanguage slice0).operands.Event
      (sum43Run.loaded.input.stageSource.project)).result sum43Run.output q o) :
    o = .returned 43 ByteArray.empty := by
  have observed := sum43Run.observes (Option.some_get sum43Decoded).symm reached finished
  rw [sum43Eval] at observed
  change some (.returned 43 ByteArray.empty) = some o at observed
  exact (Option.some.inj observed).symm

-- The changed program does not evaluate to 42, so `Evaluated.observes` cannot give the fixture's
-- guarantee at `sum43`'s bytes.
example : ConcreteSpec.Slice0Source.eval (sum43Run.program?.get sum43Decoded) ≠ .ok 42 := by
  rw [sum43Eval]; decide

/-- The refusal a run on `bytes` reports on `route`, if it fails. -/
def refusal (bytes : BuildBytes) (route : Route) : Option Refusal :=
  match bytes.run .lcb route target with
  | .error r => some r
  | .ok _ => none

/-- The fixture with an overlong encoding of `/` (`C0 AF`) in a trailing line comment. -/
def overlong : BuildBytes :=
  { answer with source := "fn main() -> u8 { return 20 + 22; } //".toUTF8 ++ ⟨#[0xC0, 0xAF, 0x0A]⟩ }

-- The lexer's decoder refuses the overlong sequence at its first byte (offset 38) under `Lexed@2`,
-- before the parser runs, on both routes.
example : ∀ route, refusal overlong route =
    some (.source (.lexical (.encoding .overlong) ⟨38, 39, 1, 39, ⟨0⟩⟩)) := by
  intro route; cases route <;> decide +kernel

example : (RefusalCause.lexical (.encoding .overlong) ⟨38, 39, 1, 39, ⟨0⟩⟩).rule =
    ⟨``Slice0Rules.Lexed, 2⟩ := rfl

/-- The fixture's path with its `a` (byte 13) replaced by `E1`, not ASCII. -/
def nonAsciiPath : BuildBytes :=
  { answer with path := "tests/slice0/".toUTF8 ++ ⟨#[0xE1]⟩ ++ "nswer.con".toUTF8 }

-- Path admission refuses the byte with its `nonAscii` rule at offset 13.
example : ∀ route, (refusal nonAsciiPath route).map (fun
    | .path failure => (failure.violation.reason, failure.violation.location.offset)
    | _ => (.empty, 0)) = some (.nonAscii, 13) := by
  intro route; cases route <;> decide +kernel

/-- The fixture with a manifest pinning a language-rules version this compiler does not declare. -/
def badPin : BuildBytes :=
  { answer with manifest := some "language-rules-version = \"9.9\"\n".toUTF8 }

-- The manifest's resolution refuses the pin.
example : ∀ route, (refusal badPin route).map (fun
    | .manifest (.languagePin (.unsupported _ _) _) => true
    | _ => false) = some true := by
  intro route; cases route <;> decide +kernel

end ConcreteChecks.StageInterfaces.Slice0Bytes
