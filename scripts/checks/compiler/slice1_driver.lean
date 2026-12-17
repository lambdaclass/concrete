import Concrete.BIR
import Concrete.Interfaces.Carriers
import Concrete.Interfaces.Contracts
import Concrete.Interfaces.Pipeline
import Concrete.Lex
import Concrete.Parse
import Concrete.Refusal
import ConcreteSpec.Admission.Types
import ConcreteSpec.Proofs.Checker
import ConcreteSpec.Proofs.SliceGrammar
import ConcreteSpec.Proofs.StageParser
import ConcreteSpec.Spec.Authority
import ConcreteSpec.Spec.Basics
import ConcreteSpec.Spec.Borrow
import ConcreteSpec.Spec.Exec
import ConcreteSpec.Spec.GrammarData
import ConcreteSpec.Spec.Ident
import ConcreteSpec.Spec.Manifest
import ConcreteSpec.Spec.Observation
import ConcreteSpec.Spec.Outcome
import ConcreteSpec.Spec.ProjectPolicy
import ConcreteSpec.Spec.Slice1Checker
import ConcreteSpec.Spec.Slice1Ownership
import ConcreteSpec.Spec.Slice1Semantics
import ConcreteSpec.Spec.Slice1SourceSemantics
import ConcreteSpec.Spec.Slice1Syntax
import ConcreteSpec.Spec.SliceGrammar
import ConcreteSpec.Spec.Surface0
import ConcreteSpec.StageGrammar
import ConcreteSpec.StageGrammarCore
import ConcreteSpec.StageInterface
import ConcreteSpec.Surface1
import ConcreteSpec.Surface1Elaboration
import Concrete.Driver.Registry
import Concrete.Driver.Project
import Concrete.Driver.Reference
import Concrete.Stages
import ConcreteSpec.Spec.Examples
import ConcreteSpec.Spec.Rules
import ConcreteSpecEvidence.ExecExamples
import ConcreteSpecEvidence.Rules
import ConcreteSpecEvidence.Slice1Source
import ConcreteChecks.Conformance.Export
import Concrete.CheckAnswer

open ConcreteSpec.Core (PremiseId)
open ConcreteSpec.Project
open Concrete.Driver
open ConcreteSpec.Core.ProjectRegistry (facts supported package function)

private def expect (label : String) (condition : Bool) : IO Unit :=
  unless condition do throw (IO.userError s!"slice 1 driver control failed: {label}")

/-- `expect` in a check run by `main`: a failed control is the check's verdict. -/
private def expectCheck (label : String) (condition : Bool) : Concrete.CheckAnswer.Check Unit :=
  Concrete.CheckAnswer.require condition s!"slice 1 driver control failed: {label}"

private def premise : PremiseId := ⟨.stack, .package package ⟨⟨"stack"⟩⟩⟩

private def requireRefusal (clause : Clause) (bad : FunctionFacts) (source : EvidenceOrigin)
    (reason : Violation) : IO Unit :=
  match checkClause ⟨clause, []⟩ bad with
  | .ok () => expect "planted policy violation" false
  | .error detail => do
    expect "policy clause" (decide (detail.clause = clause))
    expect "policy function" (decide (detail.function = bad.name))
    expect "policy source" (decide (detail.source = source))
    expect "policy reason" (decide (detail.violation = reason))

#eval expect "pending admission has no specification rule"
  (!ConcreteSpec.Core.registeredRules.any fun rule =>
    rule.name.toString == "ConcreteSpec.Project.ManifestAdmitted")

#eval show IO Unit from do
  let requests := predictable [] ++ [⟨.terminates, []⟩, ⟨.stackBound, []⟩, ⟨.maxStackBytes 32, []⟩]
  expect "all clauses accept established facts" ((Project.checkScope [] (.resolved requests [facts] [])).isOk)
  requireRefusal .noAlloc {facts with allocates := .established true [] (.site ⟨0⟩)} (.site ⟨0⟩) .contradicted
  requireRefusal .noAlloc {facts with allocates := .unknown (.site ⟨0⟩)} (.site ⟨0⟩) .unknown
  requireRefusal .noBlocking {facts with blocks := .established true [] (.site ⟨1⟩)} (.site ⟨1⟩) .contradicted
  requireRefusal .noForeignCalls {facts with callsForeign := .established true [] (.site ⟨2⟩)} (.site ⟨2⟩) .contradicted
  requireRefusal .terminates {facts with terminates := .established false [] (.site ⟨3⟩)} (.site ⟨3⟩) .contradicted
  requireRefusal .stackBound {facts with stackBytes := .unknown (.site ⟨4⟩)} (.site ⟨4⟩) .unknown
  requireRefusal (.maxStackBytes 31) facts .function .contradicted
  let conditional := {facts with stackBytes := .established 32 [premise] (.site ⟨4⟩)}
  requireRefusal .stackBound conditional (.site ⟨4⟩) (.unacceptedAssumption premise)
  expect "named premise accepted" ((checkClause ⟨.stackBound, [premise]⟩ conditional).isOk)
  let foreignPremise : PremiseId := ⟨.stack, .package
    { package with name := ⟨"dependency"⟩ } ⟨⟨"stack"⟩⟩⟩
  expect "same key in another package cannot discharge a premise"
    (!(checkClause ⟨.stackBound, [foreignPremise]⟩ conditional).isOk)
  let dep := Project.Scope.resolved [⟨.stackBound, [premise]⟩] [conditional] []
  expect "dependency cannot relax inherited requirement"
    (!(Project.checkScope [] (.resolved [⟨.stackBound, []⟩] [] [.resolved [] [] [dep]])).isOk)
  expect "unresolved dependency refused"
    (!(Project.checkScope requests (.resolved [] [] [.unresolved package])).isOk)
  expect "duplicate additions are recorded once"
    (decide (assumptionDiff [] [premise, premise] = ⟨[premise], []⟩))
  expect "reordering assumptions leaves an empty diff"
    (decide (assumptionDiff [premise, foreignPremise] [foreignPremise, premise, premise] = ⟨[], []⟩))
  expect "assumption removal is visible"
    (decide (assumptionDiff [premise] [] = ⟨[], [premise]⟩))
  expect "standalone pin selection" (decide (selectLanguage supported .standalone = .ok supported))
  expect "missing project pin" (decide (selectLanguage supported (.project none) = .error .missing))
  let other : LanguageRulesVersion := ⟨2, 0⟩
  expect "unsupported project pin"
    (decide (selectLanguage supported (.project (some other)) = .error (.unsupported other supported)))

#eval show IO Unit from do
  let source := r"fn main() -> u8 { return 42; }"
  -- A refusal of the source is a failed control that names the refusal (ISS-0195).
  let accepted {α : Type} (step : String) : Except Concrete.Refusal α → IO α
    | .ok value => pure value
    | .error refusal => throw (IO.userError
        s!"slice 1 driver control failed: the compiler refuses answer.con ({step}): {refusal.render}")
  let input ← accepted "loading" (Concrete.Stages.Input.load "answer.con" source.toUTF8)
  -- `Project.mirFacts` reads the scalar MIR, which the admitted Core of this source lowers to.
  let ast ← accepted "parsing" (Concrete.Parse.parseBytes input.source)
  let mir ← accepted "lowering to MIR"
    (Concrete.Admission.prepareParsed .admission ast >>= Concrete.Admission.check >>= Concrete.MIR.lower)
  let actual := Project.mirFacts function mir
  let .ok [coverage] := Project.checkScope [] (.resolved (predictable []) [actual] [])
    | throw (IO.userError "compiled function did not satisfy predictable")
  expect "coverage names the function and all checked requirements"
    (decide (coverage.function = function ∧ coverage.requirements = predictable []))
  requireRefusal .stackBound actual .function .unknown

private abbrev lcbProfile : Concrete.Interfaces.Profile := productionProfile .lcb .x86_64Linux Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes

example :
    let bytes := r"fn main() -> u8 { return '!x'; }".toUTF8
    let cause := ConcreteSpec.StageInterface.RefusalCause.lexical (.byte .unterminated) ⟨27, 28, 1, 28, ⟨0⟩⟩
    loadRun .lcb (production lcbProfile) .checked "main.con" bytes = .error (.source cause) ∧
      loadRun .lcb (production lcbProfile) .unchecked "main.con" bytes = .error (.source cause) :=
  ⟨KernelEval.load_refusal_of_sparse (by decide +kernel),
    KernelEval.load_refusal_of_sparse (by decide +kernel)⟩

-- A comment cannot add a seventeenth path segment.
example :
    let text := "[a.b.c.d.e.f.g.h.i.j.k.l.m.n.o.p]\n#ok" ++ String.singleton (Char.ofNat 1)
    Manifest.DepthAccepted text ∧ ¬ Manifest.SyntaxAccepted text ∧
      Project.parseManifest text = .error (.invalid (.malformed ⟨37, 38⟩)) := by
  cbv <;> decide

-- Every quoted key starts at the first delimiter, including an empty key.
-- At ordinary depth the first two quotes can still be completed with =0.
example :
    let header := "[a.b.c.d.e.f.g.h.i.j.k.l.m.n.o.p]\n"
    let exceeded : Except Concrete.ManifestRefusal Unit := .error (.invalid (.depth ⟨34, 35⟩))
    Project.parseManifest (header ++ "\"") = exceeded ∧
    Project.parseManifest (header ++ "\"\"") = exceeded ∧
    Project.parseManifest (header ++ "\"\"\"") = exceeded ∧
    Project.parseManifest "\"\"=0" = .ok () ∧
    Project.parseManifest "\"\"\"" = .error (.invalid (.malformed ⟨2, 3⟩)) := by
  cbv <;> decide

-- Nested arrays reach the actual lookahead, including EOF and an invalid comment byte.
example : Project.parseManifest "a=[[[[[0]]]]]" = .ok () ∧
    Project.parseManifest "a=[[[[[" = .error (.invalid (.malformed ⟨7, 7⟩)) ∧
    Project.parseManifest "a=[[[[[[[[[[[[[[[[" = .error (.invalid (.depth ⟨17, 18⟩)) ∧
    Project.parseManifest ("a = [[[[[[[[[[[[[[[ #ok" ++ String.singleton (Char.ofNat 1)) =
      .error (.invalid (.malformed ⟨23, 24⟩)) := by
  cbv <;> decide

-- A missing token binds EOF. A wrong token binds its own byte range,
-- including after multibyte text or before a later unterminated quote.
example : Project.parseManifest "\"é\" = [" = .error (.invalid (.malformed ⟨8, 8⟩)) ∧
    Project.parseManifest "x = [0 1]" = .error (.invalid (.malformed ⟨7, 8⟩)) ∧
    Project.parseManifest "]\nx = \"open" = .error (.invalid (.malformed ⟨0, 1⟩)) ∧
    Project.manifestText ⟨#[120, 61, 0xc2]⟩ = .error (.encoding ⟨3, 3⟩) := by
  cbv <;> decide

private def manifestRule (text : String) :=
  match Project.parseManifest text with
  | .error e => e.ruleId
  | .ok () => none

#eval show IO Unit from do
  let valid := Project.parseManifest "[policy]\n[assumptions]\n"
  expect "valid TOML table syntax" valid.isOk
  match Project.parseManifest "[policy\n" with
  | .error (.invalid (.malformed _)) => pure ()
  | _ => expect "malformed header" false
  match Project.parseManifest "[policy]\nx = true\nx = false\n" with
  | .error (.invalid (.redefined ["policy", "x"] ⟨18, 19⟩)) => pure ()
  | _ => expect "duplicate assignment names its path at the second definition" false
  let quotes := String.ofList (List.replicate 40 '[')
  let quoted := Project.parseManifest s!"x = \"{quotes}\" # {quotes}\n"
  expect "brackets in quoted values and comments" quoted.isOk
  let arrayAtDepth := fun depth =>
    "x = " ++ String.ofList (List.replicate depth '[') ++
      "true" ++ String.ofList (List.replicate depth ']')
  let limit := Project.parseManifest (arrayAtDepth (Project.manifestDepthLimit - 1))
  expect "array at depth limit" limit.isOk
  match Project.parseManifest (arrayAtDepth Project.manifestDepthLimit) with
  | .error (.invalid (.depth _)) => pure ()
  | _ => expect "excess nesting" false
  let segments := fun n => String.intercalate "." (List.replicate n "a")
  let nested := fun n =>
    "[" ++ segments 8 ++ "]\n" ++ segments n ++ " = true\n"
  expect "combined header and dotted path at limit" (Project.parseManifest (nested 8)).isOk
  expect "combined header and dotted path exceeds limit"
    (decide (manifestRule (nested 9) = some Manifest.depthRule))
  let inlineAt := fun n => "[" ++ segments 8 ++ "]\nx = " ++ r"{" ++ segments n ++ " = true}\n"
  expect "combined inline table path at limit" (Project.parseManifest (inlineAt 6)).isOk
  expect "depth includes inline table keys"
    (decide (manifestRule (inlineAt 7) = some Manifest.depthRule))
  for (table, cost) in [(r"{}", 1), (r"{ y = true }", 2)] do
    for extra in [0, 1] do
      let n := Project.manifestDepthLimit - cost + extra
      let arrays := n - 1
      for text in [segments n ++ " = " ++ table,
          "[" ++ segments (n - 1) ++ "]\nx = " ++ table,
          "x = " ++ String.ofList (List.replicate arrays '[') ++ table ++
            String.ofList (List.replicate arrays ']')] do
        expect ("inline table at depth boundary: " ++ text)
          (if extra == 0 then (Project.parseManifest text).isOk else manifestRule text == some Manifest.depthRule)
  for text in ["a.b = 1\n[a]\nc = 2\n", "[a]\nb.c = 1\n[a.b]\nd = 2\n",
      "[a.b]\nx = 1\n[a]\nb.y = 2\n", "x = 00", "x = -01", "# " ++ String.singleton (Char.ofNat 0),
      "# " ++ String.singleton (Char.ofNat 1), "x = \"\"\"a\\\n \r b\"\"\""] do
    expect ("malformed manifest: " ++ reprStr text)
      (decide (manifestRule text = some Manifest.syntaxRule))
  for text in ["[a.b]\nx = 1\n[a]\nc = 2\n", "a.b = 1\na.c = 2\n[a.d]\ne = 3\n",
      "x = 0\ny = -10\n#\t comment", "x = \"\"\"a\\\r\n \t\r\n b\"\"\""] do
    expect ("valid manifest: " ++ reprStr text) (Project.parseManifest text).isOk
  expect "quoted dots are one segment"
    (Project.parseManifest ("\"" ++ segments 20 ++ "\".a = true\n")).isOk
  expect "duplicate decoded key"
    (decide (manifestRule "a = true\n\"\\u0061\" = false\n" = some Manifest.syntaxRule))
  expect "single-line string does not consume following lines"
    (decide (manifestRule ("a = \"unterminated\n" ++ arrayAtDepth 40) = some Manifest.syntaxRule))
  expect "multiline string hides delimiters and consumes a closing run"
    (Project.parseManifest ("a = \"\"\"\n" ++ quotes ++ "\"\"\"\"\"\nb = true\n")).isOk
  match Project.parseManifest (String.ofList (List.replicate (Project.manifestByteLimit + 1) ' ')) with
  | .error .size => pure ()
  | _ => expect "oversize manifest" false
  expect "invalid UTF-8" (decide (Project.manifestText ⟨#[120, 61, 255]⟩ = .error (.encoding ⟨2, 3⟩)))

/-- The process status of an observation. -/
private def observedStatus : ConcreteSpec.Transition.Observation → Option UInt8
  | .returned status _ | .trapped status _ _ _ | .startupRefused status _ => some status
  | .resourceExhausted => none

#eval show IO Unit from do
  let some component := Reference.Component.ofChecked ConcreteSpec.Examples.moveThenConsume
    | throw (IO.userError "reference component refused")
  let launcher : Reference.Launcher := ⟨component⟩
  let observed := (launcher.run (fun _ => none) 10).observation.bind observedStatus
  expect "reference observation" (observed == some 42)
  expect "planted wrong expected exit status" (observed != some 41)
  expect "fuel exhaustion remains explicit"
    (decide ((launcher.run (fun _ => none) 0).outcome = .outOfFuel))
  expect "use after move component refused"
    ((Reference.Component.ofChecked ConcreteSpec.Examples.useAfterMove).isNone)

open ConcreteSpec.Core.Exec in
#eval show IO Unit from do
  let config := Demo.start ⟨[], .int, ⟨0⟩, Demo.callLog 42⟩ [] .init
  let .executed report := Reference.replay Demo.prog (some config) Demo.env 30
    | throw (IO.userError "configured reference launcher refused")
  expect "reference replay retains events" (report.events == [42])
  let .executed silent := Reference.replay Demo.prog (some config) (fun _ _ _ _ _ => none) 30
    | throw (IO.userError "configured reference launcher refused")
  expect "silent oracle is distinguished from a successful run"
    (match silent.ending with | .noAnswer => true | _ => false)
  expect "absent startup configuration refuses before evaluation"
    (match Reference.replay Demo.prog none Demo.env 30 with
     | .startupRefused => true
     | _ => false)

#eval show IO Unit from do
  let program := ConcreteSpec.Authority.prog
  let permitted : ConcreteSpec.Authority.ProgOk ConcreteSpec.Authority.prog := by decide
  let .ok trace := Reference.replayAuthority program permitted [(.stdout, 99)] 10
    | throw (IO.userError "configured authority launch refused")
  expect "authority trace retains both writes on the configured grant"
    (decide (trace.events = [⟨.writeStdout, 99⟩, ⟨.writeStdout, 99⟩] ∧ trace.complete = true))
  for grants in [[], [(.stdin, 99)]] do
    let .error observation := Reference.replayAuthority program permitted grants 10
      | throw (IO.userError "missing output grant was accepted")
    expect "missing or mismatched launch grant reports status 125"
      (match observation with | .startupRefused 125 stderr => stderr.isEmpty | _ => false)

#eval IO.FS.withTempDir fun dir => do
  let path := dir / "Concrete.toml"
  expect "missing directory entry permits standalone" ((← Project.checkInvocation (fun _ => pure ()) path).isOk)
  IO.FS.writeFile path "language-rules-version = \"0.1\"\n"
  match ← Project.checkInvocation (fun _ => pure ()) path with
  | .ok r =>
    expect "a pinned manifest selects the supported version"
      (r.version == ConcreteSpec.Project.supportedLanguage)
    let digest := Concrete.Evidence.Digest.sha .manifest "language-rules-version = \"0.1\"\n".toUTF8
    expect "a pinned manifest records the digest of its exact bytes"
      (match digest with
        | some d => r.identity == Project.ManifestIdentity.present d
        | none => false)
  | .error _ => expect "a pinned manifest resolves" false
  IO.FS.writeFile path "language-rules-version = \"0.1\"\n[policy]\n[assumptions]\n"
  match ← Project.checkInvocation (fun _ => pure ()) path with
  | .error (.schema (.unknown (.table ["assumptions"]) _)) => pure ()
  | _ => expect "the assumptions table is unknown in slice 0" false
  IO.FS.writeFile path "[policy]\n[assumptions]\n"
  match ← Project.checkInvocation (fun _ => pure ()) path with
  | .error (.languagePin .missing _) => pure ()
  | _ => expect "an unpinned manifest is refused for its pin before its tables" false
  IO.FS.writeFile path "[policy\n"
  match ← Project.checkInvocation (fun _ => pure ()) path with
  | .error (.invalid (.malformed _)) => pure ()
  | _ => expect "malformed project never falls back" false
  IO.FS.removeFile path
  IO.FS.createDir path
  match ← Project.checkInvocation (fun _ => pure ()) path with
  | .error (.read _) => pure ()
  | _ => expect "non-file project entry refused" false

-- The slice 0 manifest schema (the required `language-rules-version` pin and `[budgets]
-- ssa-work-ticks`, decided 2026-12-06), through the compiler's own resolver on manifest bytes
-- (`Project.resolve`, which `concrete build` and certificate replay both run).
#eval show IO Unit from do
  let resolved (text : String) := Project.resolve (some text.toUTF8)
  let pin := "language-rules-version = \"0.1\"\n"
  let ticks (text : String) : Option Nat :=
    match resolved text with
    | .ok r => r.settings.ssaWorkTicks
    | .error _ => none
  let refusal (text : String) : Option Concrete.ManifestRefusal :=
    match resolved text with
    | .ok _ => none
    | .error e => some e
  let renderAt (text : String) (e : Concrete.ManifestRefusal) :=
    (Concrete.Refusal.manifest e).renderIn { manifest := some text.toUTF8 }
  let render (e : Concrete.ManifestRefusal) := (Concrete.Refusal.manifest e).render
  let key := pin ++ "[budgets]\nssa-work-ticks = "
  -- Both endpoints are accepted.
  expect "accepts the least limit" (ticks (key ++ "1\n") == some 1)
  expect "accepts the 64-bit ceiling"
    (ticks (key ++ "9223372036854775807\n") == some 9223372036854775807)
  expect "accepts a dotted key at the root" (ticks (pin ++ "budgets.ssa-work-ticks = 7\n") == some 7)
  expect "accepts the pin after the table's keys"
    (ticks ("budgets.ssa-work-ticks = 7\n" ++ pin) == some 7)
  -- The header, dotted-key and inline-table forms of `budgets` are the same table.
  for text in [key ++ "7\n", pin ++ "budgets.ssa-work-ticks = 7\n",
      pin ++ "budgets = { ssa-work-ticks = 7 }\n", "budgets = {ssa-work-ticks=7}\n" ++ pin] do
    expect s!"{repr text} selects the limit 7" (ticks text == some 7)
  -- An inline table is closed: no header or dotted key may add to it.
  for text in [pin ++ "budgets = {}\n[budgets]\n", pin ++ "budgets = {}\nbudgets.ssa-work-ticks = 7\n",
      pin ++ "budgets = { ssa-work-ticks = 7, ssa-work-ticks = 8 }\n"] do
    match refusal text with
    | some (.invalid (.redefined ..)) | some (.invalid (.malformed _)) => pure ()
    | _ => expect s!"{repr text} is refused by the bounded syntax" false
  -- A pin alone, an empty table and the explicit default select single-file mode's version and
  -- profile.
  let selected := fun (manifest : Option ByteArray) =>
    match Project.resolve manifest with
    | .ok r =>
      some (r.version, Concrete.Driver.productionProfile .lcb .x86_64Linux
        (Concrete.Driver.ssaWorkOf r.settings) (Concrete.Driver.imageStackBytesOf r.settings))
    | .error _ => none
  let standalone := selected none
  expect "single-file mode selects the supported version and the default limits"
    (standalone.map (·.1) == some ConcreteSpec.Project.supportedLanguage &&
      standalone.map (·.2.maxSSAWork) == some 64000000 &&
      standalone.map (·.2.maxImageStackBytes) == some 8388608)
  for text in [pin, pin ++ "[budgets]\n", pin ++ "budgets = {}\n", key ++ "64000000\n",
      pin ++ "[policy]\n", pin ++ "policy = {}\n", pin ++ "[policy]\nmax-stack-bytes = 8388608\n"] do
    let chosen := selected (some text.toUTF8)
    expect s!"{repr text} selects the single-file version and profile"
      (chosen.isSome && chosen.map (·.1) == standalone.map (·.1) &&
        chosen.map (·.2.maxSSAWork) == standalone.map (·.2.maxSSAWork) &&
        chosen.map (·.2.maxBIRSlots) == standalone.map (·.2.maxBIRSlots) &&
        chosen.map (·.2.maxImageStackBytes) == standalone.map (·.2.maxImageStackBytes))
  -- `[policy] max-stack-bytes` is the profile's image stack budget, which the image claim compares the
  -- image's demand with (docs/decisions.md, ruling of 2026-12-11 on an image's stack demand, item 3).
  let smallStack := selected (some (pin ++ "[policy]\nmax-stack-bytes = 32\n").toUTF8)
  expect "policy.max-stack-bytes = 32 is the profile's image stack budget and changes no other limit"
    (smallStack.map (·.2.maxImageStackBytes) == some 32 &&
      smallStack.map (·.2.maxSSAWork) == standalone.map (·.2.maxSSAWork) &&
      smallStack.map (·.2.maxBIRSlots) == standalone.map (·.2.maxBIRSlots))
  -- Every TOML string form of the canonical text is the pin.
  for quoted in ["'0.1'", "\"\"\"0.1\"\"\"", "'''0.1'''", "\"\\u0030.1\""] do
    expect s!"the pin {quoted} selects the supported version"
      ((selected (some s!"language-rules-version = {quoted}\n".toUTF8)).map (·.1) ==
        some ConcreteSpec.Project.supportedLanguage)
  -- A missing pin is cited at the document, before the schema, also beside an override and beside
  -- tables and keys the schema refuses.
  for text in ["", "[budgets]\n", "[budgets]\nssa-work-ticks = 200000000\n", "[policy]\n",
      "[budgets]\nlanguage-rules-version = \"0.1\"\n", "x = { language-rules-version = \"0.1\" }\n",
      "[budgets]\nssa-work-ticks = 0\n", "[budgets]\nssa-work-ticks = 1.5\n",
      "[[workspace.members]]\nname = 'a'\n"] do
    match refusal text with
    | some e@(.languagePin .missing ⟨0, 0⟩) =>
      expect s!"{repr text} names the missing pin"
        (renderAt text e == "MANIFEST-PIN: Concrete.toml is missing required key 'language-rules-version' \
          (supported value \"0.1\") [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml:1:1, bytes 0..0]")
    | _ => expect s!"{repr text} refuses for the missing pin" false
  -- A well-formed unsupported pin is cited at its whole value, delimiters included.
  let unsupported := "language-rules-version = \"0.2\"\n[budgets]\nssa-work-ticks = 200000000\n"
  match refusal unsupported with
  | some e@(.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) =>
    expect "an unsupported pin names both versions"
      (renderAt unsupported e == "MANIFEST-PIN: Concrete.toml key 'language-rules-version' requests \"0.2\". \
        This compiler supports \"0.1\". [rule ConcreteSpec.Project.LanguagePinAccepted@1, Concrete.toml:1:26, bytes 25..30]")
  | _ => expect "an unsupported pin is refused at its value" false
  -- The pin gate reads the pin before any table or key: a pin this compiler does not declare is
  -- refused for its pin beside tables a later version could define and values this version refuses.
  -- The bounded parse reads the whole TOML 1.0.0 grammar before the pin gate, so every value and
  -- header form a later version could use reaches the gate: floats (exponents, inf and nan),
  -- every date-time type, nested, mixed and multi-line arrays, every string form and arrays of
  -- tables, also in place of a version 0.1 key.
  for rest in ["[policy]\nx = 1\n", "[tool.formatter]\nwidth = 2\n", "dependencies = {}\n",
      "[budgets]\nssa-work-ticks = 0\nbir-frame-slots = 9\n",
      "[policy]\nx = 1.5\n", "[policy]\nx = 6.626e-34\ny = -inf\nz = nan\n",
      "[policy]\nwhen = 1979-05-27T07:32:00-07:00\nutc = 1979-05-27 07:32:00Z\n",
      "[policy]\nlocal = 1979-05-27T07:32:00.999\nday = 1979-05-27\nat = 07:32:00\n",
      -- Leap seconds where one can occur: 23:59:60 UTC on a month's last day, after the offset; a
      -- local date-time some offset puts there; a local time in any minute; a leap day.
      "[policy]\nend = 2016-12-31T23:59:60Z\neast = 2017-01-01T00:59:60+01:00\nwest = 2016-12-31T15:59:60-08:00\n",
      "[policy]\nlocal = 2017-01-01T07:32:60\nat = 07:32:60\nleap = 2024-02-29\n",
      "[policy]\nx = [[1, 2.5], ['a', \"b\", '''c''', \"\"\"d\"\"\"], [1979-05-27, 07:32:00]]\n",
      "[policy]\nx = [\n  1, # one\n  2,\n]\n",
      "[[workspace.members]]\nname = 'a'\n[[workspace.members]]\nname = 'b'\n",
      "[budgets]\nssa-work-ticks = 1.5\n", "budgets.ssa-work-ticks = 1979-05-27\n"] do
    match refusal ("language-rules-version = \"0.2\"\n" ++ rest) with
    | some e@(.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) =>
      expect s!"0.2 with {repr rest} is refused for its pin"
        ((render e).startsWith "MANIFEST-PIN: Concrete.toml key 'language-rules-version' requests \"0.2\"")
    | _ => expect s!"0.2 with {repr rest} is refused for its pin at its value" false
  -- A second 60 where no leap second can occur, or a day its month lacks, is not TOML: the bounded
  -- syntax refuses it at the whole value before the pin gate reads the pin, so even a version 0.2
  -- manifest is `MANIFEST-SYNTAX`, not `MANIFEST-PIN`. Each value differs from an accepted one only
  -- in the field the leap-second or calendar rule judges.
  let gated := "language-rules-version = \"0.2\"\n[policy]\nwhen = "
  for value in ["1979-05-27T07:32:60Z", "2016-12-30T23:59:60Z", "2016-12-31T23:59:60+01:00",
      "2017-01-01T23:59:60", "2017-01-02T07:32:60", "2023-02-29", "1900-02-29"] do
    match refusal (gated ++ value ++ "\n") with
    | some e@(.invalid (.badValue span)) =>
      expect s!"0.2 with {value} is refused at its whole value before the pin gate"
        (span == ⟨gated.utf8ByteSize, gated.utf8ByteSize + value.utf8ByteSize⟩)
      expect s!"0.2 with {value} is a syntax refusal"
        ((render e).startsWith "MANIFEST-SYNTAX: Concrete.toml is malformed [rule \
          ConcreteSpec.Project.Manifest.SyntaxAccepted@3")
    | _ => expect s!"0.2 with {value} is refused by the bounded syntax before the pin gate" false
  -- A malformed pin is a value refusal, also before the tables.
  match refusal "language-rules-version = \"0.01\"\n[policy]\n" with
  | some (.schema (.languageRulesVersion _ ⟨25, 31⟩)) => pure ()
  | _ => expect "a malformed pin is refused before an unknown table" false
  match refusal ("language-rules-version = '''0.2'''\n") with
  | some (.languagePin (.unsupported ⟨0, 2⟩ _) ⟨25, 34⟩) => pure ()
  | _ => expect "an unsupported multi-line literal pin is cited at its whole value" false
  -- A malformed or wrongly typed pin is a value refusal, cited at the whole value.
  for value in ["\"00.1\"", "\"0.01\"", "\"0.1.0\"", "\"1\"", "\"0.1 \"", "\"v0.1\"", "\"\"", "1",
      "true", "[\"0.1\"]", "{ major = 0 }", "[\n  \"0.1\",\n]", "0.1", "1e0", "inf",
      "1979-05-27", "1979-05-27T07:32:00Z", "07:32:00"] do
    match refusal s!"language-rules-version = {value}\n" with
    | some e@(.schema (.languageRulesVersion _ span)) =>
      expect s!"the pin {value} is refused at its whole value"
        (span == ⟨25, 25 + value.utf8ByteSize⟩)
      expect s!"the pin {value} names the canonical form"
        ((render e).startsWith "MANIFEST-VALUE: Concrete.toml key 'language-rules-version' must be a \
          string in canonical MAJOR.MINOR form, for example \"0.1\" [rule \
          ConcreteSpec.Project.Manifest.LanguageRulesVersionValueAccepted@1")
    | _ => expect s!"the pin {value} is refused as a value" false
  -- A float pin is a value of the wrong type.
  match refusal "language-rules-version = 0.1\n" with
  | some (.schema (.languageRulesVersion .float ⟨25, 28⟩)) => pure ()
  | _ => expect "a float pin is refused as a value at its whole value" false
  match refusal (pin ++ pin) with
  | some (.invalid (.redefined ["language-rules-version"] _)) => pure ()
  | _ => expect "a duplicate pin is refused" false
  -- Out-of-range and wrongly typed values name the key, with the value's span.
  let valueRefused (label value : String) (expected : ConcreteSpec.Project.Manifest.Value) := do
    let text := key ++ value ++ "\n"
    let start := key.utf8ByteSize
    match refusal text with
    | some (.schema (.ssaWorkTicks found span)) =>
      expect s!"{label} is refused with its value and whole span"
        (found == expected && span == ⟨start, start + value.utf8ByteSize⟩)
      let rendered := (Concrete.Refusal.manifest (.schema (.ssaWorkTicks found span))).render
      expect s!"{label} names the key and the range"
        (rendered.startsWith "MANIFEST-VALUE: Concrete.toml: `budgets.ssa-work-ticks` must be an integer from 1 to 9,223,372,036,854,775,807")
    | _ => expect s!"{label} is refused as a budget value" false
  valueRefused "zero" "0" (.integer 0)
  valueRefused "a negative integer" "-1" (.integer (-1))
  valueRefused "negative zero" "-0" (.integer 0)
  valueRefused "one above the ceiling" "9223372036854775808" (.integer 9223372036854775808)
  valueRefused "one above the ceiling, in hexadecimal" "0x8000000000000000" (.integer 9223372036854775808)
  valueRefused "a negative integer with separators" "-1_000" (.integer (-1000))
  valueRefused "a string" "\"64000000\"" (.string "64000000")
  valueRefused "a boolean" "true" (.boolean true)
  valueRefused "an array" "[1]" .array
  valueRefused "an inline table" "{ a = 1 }" .inlineTable
  -- Every other TOML 1.0.0 value is well-formed, so it is a value refusal at its whole value.
  valueRefused "a float" "1.5" .float
  valueRefused "a float with an exponent" "6.4e7" .float
  valueRefused "a float with separators and a signed exponent" "+64_000.000_1E-0_3" .float
  valueRefused "infinity" "inf" .float
  valueRefused "negative infinity" "-inf" .float
  valueRefused "not a number" "nan" .float
  valueRefused "an offset date-time" "1979-05-27T07:32:00Z" .offsetDateTime
  valueRefused "an offset date-time with a fraction and an offset" "1979-05-27T00:32:00.999999-07:00"
    .offsetDateTime
  valueRefused "an offset date-time with a space" "1979-05-27 07:32:00+01:30" .offsetDateTime
  valueRefused "a local date-time" "1979-05-27T07:32:00" .localDateTime
  valueRefused "a local date-time with a space" "1979-05-27 00:32:00.5" .localDateTime
  valueRefused "a leap second at the end of a month" "2016-12-31T23:59:60Z" .offsetDateTime
  valueRefused "a leap second at 23:59 UTC after the offset" "2017-01-01T00:59:60+01:00" .offsetDateTime
  valueRefused "second 59 at a local 23:59 that is not 23:59 UTC" "2016-12-31T23:59:59+01:00"
    .offsetDateTime
  valueRefused "a local date-time leap second some offset reaches" "2017-01-01T07:32:60" .localDateTime
  valueRefused "a local time leap second" "07:32:60" .localTime
  valueRefused "a local date" "1979-05-27" .localDate
  valueRefused "a leap day" "2000-02-29" .localDate
  valueRefused "a local time" "07:32:00" .localTime
  valueRefused "a local time with a fraction" "00:32:00.999999" .localTime
  valueRefused "a nested array" "[[1], [2.5, 1979-05-27]]" .array
  valueRefused "a multi-line array" "[\n  1, # one\n  2,\n]" .array
  valueRefused "a literal string" "'64000000'" (.string "64000000")
  valueRefused "a multi-line string" "\"\"\"\n64000000\"\"\"" (.string "64000000")
  -- Every TOML 1.0.0 integer form decodes to its value: digit separators, `+`, and the
  -- hexadecimal, octal and binary forms, with either case of hexadecimal digit.
  for (value, n) in [("64_000_000", 64000000), ("+64000000", 64000000), ("0x3D09000", 64000000),
      ("0x3d09000", 64000000), ("0o364110000", 64000000), ("0b11110100001001000000000000", 64000000),
      ("9_223_372_036_854_775_807", 9223372036854775807), ("0x7FFF_FFFF_FFFF_FFFF", 9223372036854775807)] do
    expect s!"accepts the TOML integer {value}" (ticks (key ++ value ++ "\n") == some n)
  -- Text outside the TOML 1.0.0 grammar is not a TOML value: the bounded syntax refuses it
  -- (MANIFEST-SYNTAX, `SyntaxAccepted@3`) at the whole bare value, before the schema reads the key:
  -- malformed integers and floats, impossible dates and times, a second 60 where no leap second can
  -- occur, and a time without seconds.
  for value in ["1__0", "_1", "1_", "01", "1x", "00", "+01", "0X10", "0x", "0x_1", "+0x1", "-0b1",
      "0o8", "0b2", "1_000_", "0xG", "1.", "1.e5", "00.5", "1e", "1e_1", "Inf", "1_.0", "1.5.5",
      "1979-02-30", "1900-02-29", "1979-13-01", "24:00:00", "07:60:00", "07:32", "1979-05-27T07:32",
      "1979-05-27T07:32:00+24:00", "1979-05-27T07:32:00.", "1979-05-27 07:32",
      "1979-05-27T07:32:60Z", "2016-12-30T23:59:60Z", "2016-12-31T23:59:60+01:00",
      "2017-01-01T23:59:60", "2017-01-02T07:32:60", "2023-02-29", "1979-05-27T07:32:61"] do
    match refusal (key ++ value ++ "\n") with
    | some e@(.invalid (.badValue span)) =>
      expect s!"{value} is refused at its whole bare value"
        (span == ⟨key.utf8ByteSize, key.utf8ByteSize + value.utf8ByteSize⟩)
      expect s!"{value} is a syntax refusal"
        ((render e).startsWith "MANIFEST-SYNTAX: Concrete.toml is malformed [rule \
          ConcreteSpec.Project.Manifest.SyntaxAccepted@3")
    | _ => expect s!"{value} is refused by the bounded syntax" false
  -- `[tool]` is refused like every unlisted table until a slice defines it.
  match refusal (pin ++ "[tool]\n") with
  | some (.schema (.unknown (.table ["tool"]) _)) => pure ()
  | _ => expect "the tool table is unknown in slice 0" false
  match refusal (pin ++ "tool.x = 1\n") with
  | some (.schema (.unknown (.key ["tool", "x"]) _)) => pure ()
  | _ => expect "a tool key is unknown in slice 0" false
  -- An array of tables is a header version 0.1 does not know, even at the budgets path.
  match refusal (pin ++ "[[budgets]]\nssa-work-ticks = 5\n") with
  | some e@(.schema (.unknown (.arrayTable ["budgets"]) span)) =>
    expect "an array of tables is cited at its first path segment" (span == ⟨pin.utf8ByteSize + 2, pin.utf8ByteSize + 9⟩)
    expect "an array of tables is named"
      ((render e).startsWith "MANIFEST-KEY: Concrete.toml has unknown array of tables '[[budgets]]' \
        [rule ConcreteSpec.Project.Manifest.SchemaItemKnown@4")
  | _ => expect "an array of tables is refused as unknown" false
  -- Arrays of tables follow TOML's definition rules: a second element may redefine what the first
  -- defined below the path, and the path may not also be a table or a key.
  match refusal (pin ++ "[[x]]\n[x]\n") with
  | some (.invalid (.redefined ["x"] _)) => pure ()
  | _ => expect "a table at an array of tables' path is a redefinition" false
  match refusal (pin ++ "x = [1]\n[[x]]\n") with
  | some (.invalid (.redefined ["x"] _)) => pure ()
  | _ => expect "an array of tables at a key's path is a redefinition" false
  match refusal (pin ++ "[[x]]\n[x.y]\n[[x]]\n[x.y]\n") with
  | some (.schema (.unknown (.arrayTable ["x"]) _)) => pure ()
  | _ => expect "a second element may redefine its subtables" false
  -- A duplicate definition names the key.
  match refusal (key ++ "5\nssa-work-ticks = 6\n") with
  | some (.invalid (.redefined path _)) => expect "a duplicate key names its path" (path == ["budgets", "ssa-work-ticks"])
  | _ => expect "a duplicate key is refused" false
  match refusal (pin ++ "[budgets]\n[budgets]\n") with
  | some (.invalid (.redefined path _)) => expect "a duplicate table names its path" (path == ["budgets"])
  | _ => expect "a duplicate table is refused" false
  -- Misspelled keys and tables, keys outside their table and every other table, including
  -- `[policy]`, `[assumptions]` and `[package]` with empty headers, are unknown, before the pin.
  match refusal (pin ++ "[budgets]\nssa-work-tick = 5\n") with
  | some e@(.schema (.unknown (.key ["budgets", "ssa-work-tick"]) span)) =>
    expect "a misspelled key is cited at the key" (span.start == pin.utf8ByteSize + 10)
    expect "a misspelled key is named"
      ((render e).startsWith "MANIFEST-KEY: Concrete.toml has unknown key 'budgets.ssa-work-tick' \
        [rule ConcreteSpec.Project.Manifest.SchemaItemKnown@4")
  | _ => expect "a misspelled key is refused" false
  match refusal (pin ++ "[budget]\nssa-work-ticks = 5\n") with
  | some (.schema (.unknown (.table ["budget"]) span)) =>
    expect "a misspelled table is cited at the header" (span.start == pin.utf8ByteSize + 1)
  | _ => expect "a misspelled table is refused" false
  match refusal (pin ++ "ssa-work-ticks = 5\n") with
  | some (.schema (.unknown (.key ["ssa-work-ticks"]) _)) => pure ()
  | _ => expect "the key outside its table is refused" false
  match refusal (pin ++ "[budgets]\nlanguage-rules-version = \"0.1\"\n") with
  | some (.schema (.unknown (.key ["budgets", "language-rules-version"]) _)) => pure ()
  | _ => expect "a second pin inside a table is unknown" false
  match refusal (pin ++ "budgets = 5\n") with
  | some (.schema (.unknown (.key ["budgets"]) _)) => pure ()
  | _ => expect "a value other than a table assigned to budgets is unknown" false
  match refusal (pin ++ "budgets = { ssa-work-tick = 5 }\n") with
  | some (.schema (.unknown (.key ["budgets", "ssa-work-tick"]) span)) =>
    expect "a misspelled key in an inline table is cited at the key" (span.start == pin.utf8ByteSize + 12)
  | _ => expect "a misspelled key in an inline table is refused" false
  match refusal (pin ++ "budgets = { ssa-work-ticks = 0 }\n") with
  | some (.schema (.ssaWorkTicks (.integer 0) span)) =>
    expect "an inline value is cited at its value" (span == ⟨pin.utf8ByteSize + 29, pin.utf8ByteSize + 30⟩)
  | _ => expect "an out-of-range inline value is refused" false
  -- `[policy] max-stack-bytes` (Amendment 2026-12-06): accepted in header, dotted-key, and inline
  -- forms across the full TOML integer range 1..9223372036854775807; out-of-range and wrong types
  -- fail as MANIFEST-VALUE citing MaxStackBytesAccepted@1; unknown policy keys and aliases fail
  -- as MANIFEST-KEY citing SchemaItemKnown@4; 0.2 pin + `[policy] no-alloc = true` returns MANIFEST-PIN.
  let stackBytesOf (text : String) : Option Nat :=
    match resolved text with
    | .ok r => r.settings.maxStackBytes
    | .error _ => none
  let policyKey := pin ++ "[policy]\nmax-stack-bytes = "
  expect "accepts least max-stack-bytes" (stackBytesOf (policyKey ++ "1\n") == some 1)
  expect "accepts 64-bit ceiling max-stack-bytes"
    (stackBytesOf (policyKey ++ "9223372036854775807\n") == some 9223372036854775807)
  for text in [policyKey ++ "4096\n", pin ++ "policy.max-stack-bytes = 4_096\n",
      pin ++ "policy = { max-stack-bytes = 0x1000 }\n"] do
    expect s!"{repr text} selects max-stack-bytes 4096" (stackBytesOf text == some 4096)
  for bad in ["0", "-1", "9223372036854775808", "\"4096\"", "1.5", "true"] do
    match refusal (policyKey ++ bad ++ "\n") with
    | some e@(.schema (.maxStackBytes _ span)) =>
      expect s!"policy.max-stack-bytes = {bad} refused at whole value"
        (span == ⟨policyKey.utf8ByteSize, policyKey.utf8ByteSize + bad.utf8ByteSize⟩)
      expect s!"policy.max-stack-bytes = {bad} cites Manifest.MaxStackBytesAccepted@1"
        ((render e).startsWith "MANIFEST-VALUE: Concrete.toml: `policy.max-stack-bytes` must be an integer from 1 to 9,223,372,036,854,775,807" &&
          ((render e).splitOn "[rule ConcreteSpec.Project.Manifest.MaxStackBytesAccepted@1, Concrete.toml").length > 1)
    | _ => expect s!"policy.max-stack-bytes = {bad} refused as MANIFEST-VALUE" false
  for badPolicy in [pin ++ "[policy]\nno-alloc = true\n", pin ++ "[policy]\nmax_stack_bytes = 4096\n",
      pin ++ "policy.no-alloc = true\n"] do
    match refusal badPolicy with
    | some e@(.schema (.unknown (.key _) _)) =>
      expect s!"{repr badPolicy} cites SchemaItemKnown@4"
        (((render e).splitOn "SchemaItemKnown@4").length > 1)
    | _ => expect s!"{repr badPolicy} refused as MANIFEST-KEY" false
  match refusal (pin ++ "[[policy]]\n") with
  | some (.schema (.unknown (.arrayTable ["policy"]) _)) => pure ()
  | _ => expect "[[policy]] refused as unknown array of tables" false
  match refusal "language-rules-version = \"0.2\"\n[policy]\nno-alloc = true\n" with
  | some (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => pure ()
  | _ => expect "0.2 pin with [policy] no-alloc = true returns MANIFEST-PIN" false
  -- Every remaining reserved table is refused as unknown in every TOML form until a version defines it.
  expect "the reserved tables" (Manifest.reservedTables ==
    ["assumptions", "package", "dependencies", "workspace", "tool"])
  for table in Manifest.reservedTables do
    match refusal (pin ++ s!"[{table}]\n") with
    | some e@(.schema (.unknown (.table [t]) _)) =>
      expect s!"[{table}] names the unknown table"
        (t == table && (render e).startsWith s!"MANIFEST-KEY: Concrete.toml has unknown table '[{table}]'")
    | _ => expect s!"[{table}] is refused as an unknown table" false
    match refusal (pin ++ s!"{table} = \{}\n") with
    | some (.schema (.unknown (.table [t]) _)) => expect s!"{table} = \{} names the table" (t == table)
    | _ => expect s!"{table} as an inline table is refused as an unknown table" false
    match refusal (pin ++ s!"{table}.x = 1\n") with
    | some (.schema (.unknown (.key [t, "x"]) _)) => expect s!"{table}.x names the key" (t == table)
    | _ => expect s!"{table}.x is refused as an unknown key" false
    match refusal (pin ++ s!"[[{table}]]\n") with
    | some (.schema (.unknown (.arrayTable [t]) _)) => expect s!"[[{table}]] names the array" (t == table)
    | _ => expect s!"[[{table}]] is refused as an unknown array of tables" false
    match refusal s!"[{table}]\n" with
    | some (.languagePin .missing ⟨0, 0⟩) => pure ()
    | _ => expect s!"an unpinned [{table}] is refused for its missing pin" false
  match refusal (pin ++ "schema-version = 1\n") with
  | some (.schema (.unknown (.key ["schema-version"]) _)) => pure ()
  | _ => expect "a global schema version key is unknown" false
  match Project.resolve none with
  | .ok r =>
    expect "single-file mode selects the supported version and no override, recording no manifest"
      (r.version == ConcreteSpec.Project.supportedLanguage && r.settings == .standalone &&
        r.identity == Project.ManifestIdentity.absent)
  | .error _ => expect "single-file mode resolves" false

namespace Slice1Corpus
open ConcreteSpec
open ConcreteSpec.Core (RuleId)
open ConcreteSpec.StageInterface (sliceOne)
open ConcreteSpec.StageGrammar
open ConcreteSpecEvidence.Slice1Source

private structure ParsedSource (input : Concrete.Stages.Input) where
  tokens : List ConcreteSpec.Surface0.Token
  ast : Surface1.SourceProgram
  lexed : ConcreteSpec.Surface0.Lexes input.source tokens
  derives : Surface1.Derives tokens ast

private def parse (input : Concrete.Stages.Input) : Option (ParsedSource input) := do
  let source := { input.stageSource with slice := sliceOne }
  if zero : input.fileId = ⟨0⟩ then
    match hlex : Concrete.Lex.lexStream source with
    | .error _ => none
    | .ok stream =>
      let parser := sliceParser sliceOne
      let registered := Concrete.Interfaces.parserEntry parser (sliceParser_nonExhausted sliceOne)
      match hparse : registered.run stream with
      | .ok parsed =>
        match ht : parsed.tree with
        | .inl tree =>
          match hd : decodeSurface1 tree with
          | some ast =>
            let tokens := Concrete.Parse.surfaceTokens stream
            have loaded : source.project.fileAt source.entryFile = some input.file := input.loaded
            have scanned : Concrete.Lex.lex input.source input.fileId = .ok tokens := by
              with_unfolding_all exact Concrete.Parse.lexStream_surfaceTokens_eq loaded hlex
            have lexed : ConcreteSpec.Surface0.Lexes input.source tokens := by
              rw [zero] at scanned
              exact Concrete.Lex.lex_correct scanned
            have derives : Surface1.Derives tokens ast := by
              have success := (Concrete.Interfaces.parserEntry_run_eq_ok_iff parser
                (sliceParser_nonExhausted sliceOne) stream parsed).mp hparse
              obtain ⟨_, steps, grammar, _, _, _⟩ :=
                parserEngine_ok_sound parser stream.parserView parsed success
              have hs : stream.parserView.source.slice = sliceOne :=
                congrArg (·.slice) (Concrete.Parse.lexStream_source_eq hlex)
              rw [hs] at grammar
              obtain ⟨_, _, treeEq, decodeEq, derives⟩ := earlyGrammar_slice1_decode_some grammar
              rw [ht] at treeEq
              cases Sum.inl.inj treeEq
              rw [hd] at decodeEq
              cases Option.some.inj decodeEq
              exact derives
            some ⟨tokens, ast, lexed, derives⟩
          | none => none
        | .inr empty => nomatch empty
      | .error _ => none
  else none

private theorem admitted {input : Concrete.Stages.Input} (parsed : ParsedSource input)
    (out : Surface1.Elaborated) (lowered : Surface1.elaborate parsed.ast = some out)
    (checked : ConcreteSpec.check out.core = true) :
    Surface1.Admitted input.source out :=
  ⟨⟨parsed.tokens, parsed.ast, parsed.lexed, parsed.derives, lowered⟩,
    (ConcreteSpec.check_iff _).mp checked⟩

/-! ### The policy table's decoder

Positive and refusal controls for the 0.1 schema at slice 1's stage
(`Manifest.decodeWith Manifest.schemaV0_1Slice1`): exact decoded clauses (`PolicyKey.all` order,
whatever the written order) and stack budget, in every TOML table and integer form, the ceiling,
and the refused shapes and values, each at its exact item. -/

private def pinLine : String := "language-rules-version = \"0.1\"\n"

private def decodeSlice1 (text : String) :
    Except Project.Manifest.Refusal Project.Manifest.Settings :=
  Project.Manifest.decodeWith Project.Manifest.schemaV0_1Slice1 (pinLine ++ text)

private def decodesTo (label text : String) (clauses : List Project.Clause) (stack : Option Nat) :
    Concrete.CheckAnswer.Check Unit :=
  match decodeSlice1 text with
  | .ok settings =>
    expectCheck s!"{label}: decoded clauses and stack budget"
      (settings.clauses == clauses && settings.maxStackBytes == stack &&
        settings.pin.isSome && settings.ssaWorkTicks.isNone)
  | .error _ => expectCheck s!"{label} is accepted" false

/-- `text` is refused citing `item` at `[start, stop)` of the text after the pin. -/
private def refusedAt (label text : String) (error : Project.Manifest.SchemaError) : Concrete.CheckAnswer.Check Unit :=
  match decodeSlice1 text with
  | .error (.schema found) =>
    let base := pinLine.utf8ByteSize
    let shifted : Project.Manifest.SchemaError := match error with
      | .unknown item span => .unknown item ⟨span.start + base, span.stop + base⟩
      | .clauseValue key value span => .clauseValue key value ⟨span.start + base, span.stop + base⟩
      | .maxStackBytes value span => .maxStackBytes value ⟨span.start + base, span.stop + base⟩
      | other => other
    expectCheck s!"{label}: the expected refusal at its span" (found == shifted)
  | _ => expectCheck s!"{label} is refused by the schema" false

private def checkPolicyDecoder : Concrete.CheckAnswer.Check Unit := do
  decodesTo "no policy table" "" [] none
  decodesTo "an empty policy table" "[policy]\n" [] none
  decodesTo "every clause false" "[policy]\nno-alloc = false\nno-blocking = false\n\
    no-foreign-calls = false\nterminates = false\nstack-bound = false\n" [] none
  decodesTo "every clause true" "[policy]\nno-alloc = true\nno-blocking = true\n\
    no-foreign-calls = true\nterminates = true\nstack-bound = true\n"
    [.noAlloc, .noBlocking, .noForeignCalls, .terminates, .stackBound] none
  decodesTo "clauses in reverse order, listed in key order"
    "[policy]\nstack-bound = true\nno-foreign-calls = true\nno-alloc = true\n"
    [.noAlloc, .noForeignCalls, .stackBound] none
  decodesTo "true and false mixed" "[policy]\nno-alloc = true\nno-blocking = false\nterminates = true\n"
    [.noAlloc, .terminates] none
  decodesTo "the smallest budget" "[policy]\nmax-stack-bytes = 1\n" [] (some 1)
  decodesTo "the default budget, with separators" "[policy]\nmax-stack-bytes = 8_388_608\n" []
    (some 8388608)
  decodesTo "the ceiling" "[policy]\nmax-stack-bytes = 9223372036854775807\n" []
    (some 9223372036854775807)
  decodesTo "the ceiling in hexadecimal" "[policy]\nmax-stack-bytes = 0x7fffffffffffffff\n" []
    (some 9223372036854775807)
  decodesTo "an octal budget" "[policy]\nmax-stack-bytes = 0o20\n" [] (some 16)
  decodesTo "a binary budget" "[policy]\nmax-stack-bytes = 0b1\n" [] (some 1)
  decodesTo "dotted keys" "policy.no-blocking = true\npolicy.max-stack-bytes = 4096\n"
    [.noBlocking] (some 4096)
  decodesTo "an inline table" "policy = { terminates = true, max-stack-bytes = 64 }\n"
    [.terminates] (some 64)
  -- Every other form or value is refused at its exact item.
  refusedAt "one past the ceiling" "[policy]\nmax-stack-bytes = 9223372036854775808\n"
    (.maxStackBytes (.integer 9223372036854775808) ⟨27, 46⟩)
  refusedAt "a zero budget" "[policy]\nmax-stack-bytes = 0\n" (.maxStackBytes (.integer 0) ⟨27, 28⟩)
  refusedAt "a negative budget" "[policy]\nmax-stack-bytes = -1\n"
    (.maxStackBytes (.integer (-1)) ⟨27, 29⟩)
  refusedAt "a string budget" "[policy]\nmax-stack-bytes = \"1\"\n"
    (.maxStackBytes (.string "1") ⟨27, 30⟩)
  refusedAt "a float budget" "[policy]\nmax-stack-bytes = 1.0\n" (.maxStackBytes .float ⟨27, 30⟩)
  refusedAt "an integer clause" "[policy]\nno-alloc = 1\n" (.clauseValue .noAlloc (.integer 1) ⟨20, 21⟩)
  refusedAt "a string clause" "[policy]\nno-alloc = \"true\"\n"
    (.clauseValue .noAlloc (.string "true") ⟨20, 26⟩)
  refusedAt "an inline table as a clause" "policy.no-alloc = { a = 1 }\n"
    (.clauseValue .noAlloc .inlineTable ⟨18, 27⟩)
  refusedAt "a key below a clause" "policy.no-alloc.x = true\n"
    (.unknown (.key ["policy", "no-alloc", "x"]) ⟨0, 6⟩)
  refusedAt "an array of tables" "[[policy]]\nno-alloc = true\n" (.unknown (.arrayTable ["policy"]) ⟨2, 8⟩)
  refusedAt "a subtable" "[policy.x]\n" (.unknown (.table ["policy", "x"]) ⟨1, 7⟩)
  refusedAt "a value other than a table" "policy = 1\n" (.unknown (.key ["policy"]) ⟨0, 6⟩)
  refusedAt "an alias key" "[policy]\nno_alloc = true\n" (.unknown (.key ["policy", "no_alloc"]) ⟨9, 17⟩)
  refusedAt "an unknown key" "[policy]\npredictable = true\n"
    (.unknown (.key ["policy", "predictable"]) ⟨9, 20⟩)
  -- The stages: the compiler's (`schemaV0_1`, slice 0's closure) admits the budget alone, and the
  -- stage that admits no key refuses the policy table, as revision 3 did.
  let closure := Project.Manifest.decodeWith Project.Manifest.schemaV0_1
  expectCheck "the compiler's stage admits the budget"
    (match closure (pinLine ++ "[policy]\nmax-stack-bytes = 5\n") with
     | .ok settings => settings.maxStackBytes == some 5 && settings.clauses.isEmpty
     | .error _ => false)
  expectCheck "the compiler's stage refuses a clause key as unknown"
    (match closure (pinLine ++ "[policy]\nno-alloc = true\n") with
     | .error (.schema (.unknown (.key ["policy", "no-alloc"]) _)) => true
     | _ => false)
  expectCheck "the stage that admits no key refuses the policy table as unknown"
    (match Project.Manifest.decodeWith (Project.Manifest.schemaV0_1At []) (pinLine ++ "[policy]\n") with
     | .error (.schema (.unknown (.table ["policy"]) _)) => true
     | _ => false)
  -- The compiler renders the policy value refusals it will report once it selects slice 1's stage.
  expectCheck "a clause value refusal is MANIFEST-VALUE citing its rule"
    ((Concrete.Refusal.manifest (.schema (.clauseValue .noAlloc (.integer 1) ⟨0, 1⟩))).render.startsWith
      "MANIFEST-VALUE: Concrete.toml: `policy.no-alloc` must be a boolean, found 1 \
        [rule ConcreteSpec.Project.Manifest.PolicyClauseValueAccepted@1")
  expectCheck "a budget refusal is MANIFEST-VALUE citing its rule"
    ((Concrete.Refusal.manifest (.schema (.maxStackBytes (.integer 0) ⟨0, 1⟩))).render.startsWith
      "MANIFEST-VALUE: Concrete.toml: `policy.max-stack-bytes` must be an integer from 1 to \
        9,223,372,036,854,775,807, found 0 [rule ConcreteSpec.Project.Manifest.MaxStackBytesAccepted@1")

/-! ### The compiler reference's diagnostics

Expectations written here, independently of the program under test: a reference-located refusal's
Core position, locus and reason payload (a moved read's binding identity), and an abort's site. -/

private inductive ReferenceExpect where
  | refusal (position : Nat) (locus : ConcreteSpec.Admission.Locus)
      (reason : ConcreteSpec.Admission.Reason)
  | abort (site : Nat)

private def referenceExpectations : List (String × ReferenceExpect) :=
  [("overflow", .refusal 0 .operation .additionOverflowUnproven),
   ("bound-overflow", .refusal 0 .operation .additionOverflowUnproven),
   ("right-overflow", .refusal 1 .operation .additionOverflowUnproven),
   ("first-overflow", .refusal 0 .operation .additionOverflowUnproven),
   ("use-after-move", .refusal 2 (.operand 0) (.movedBinding ⟨0⟩)),
   ("abort", .abort 0), ("consume-abort", .abort 2), ("add-abort", .abort 1)]

private def referenceExpect? (id : String) : Option ReferenceExpect :=
  (referenceExpectations.find? (·.1 == id)).map (·.2)

/-- The checked-in published suite, which the Lean semantics runner reads. -/
private def suitePath : System.FilePath := "tests/slice1/conformance.jsonl"

/-- The source file name every case's source is loaded as. -/
private def sourcePath : String := Conformance.File.source.name

private def load (text : String) : Option Concrete.Stages.Input :=
  match Concrete.Stages.Input.load sourcePath text.toUTF8 with
  | .ok input => some input
  | .error _ => none

/-- The registered front end, as the source program a case's bytes denote. -/
private def frontEnd (text : String) : Option Surface1.SourceProgram := do
  let input ← load text
  return (← parse input).ast

/-- A produced span is the expected byte range of the case's source, at the line and column its
text gives the start. -/
private def atSpan (text : ConcreteSpec.Core.SourceText) (input : Concrete.Stages.Input)
    (span : ConcreteSpec.Surface0.Span) (expected : Conformance.Span) : Bool :=
  expected.file == .source && span.fileId == input.fileId && span.start == expected.start &&
    span.stop == expected.stop && span.line == text.lineAt expected.start &&
    span.column == text.columnAt expected.start

private def checkOrderControl (source : Slice1Source.Result) (out : Surface1.Elaborated) : Concrete.CheckAnswer.Check Unit := do
  let some swapped := swapFirstOperands out | Concrete.CheckAnswer.fail ("missing arithmetic temporaries")
  let lhs :: rhs :: _ := out.origins | Concrete.CheckAnswer.fail ("missing arithmetic origins")
  expectCheck "order control original agrees at first operator" (agrees source out)
  expectCheck "order control still overflows, at the right operator"
    (decide (coreOutcome swapped = .done (.trapped .overflow ⟨0⟩) ∧
      swapped.sites.lookup ⟨0⟩ = some rhs ∧ lhs ≠ rhs))
  expectCheck "swapped order refused by the located comparison" (!agrees source swapped)

/-- Without its first consumption, the use-after-move program's Core runs to its base's return. -/
private def checkMoveControl (source : Slice1Source.Result) (out : Surface1.Elaborated)
    (status : Nat) : Concrete.CheckAnswer.Check Unit := do
  let some skipped := dropFirstConsumption out | Concrete.CheckAnswer.fail ("missing consuming destructure")
  expectCheck "move control original agrees" (agreesOutcome source out.sites (coreOutcome out))
  expectCheck "omitting move consumption lets Core reach the base's return"
    (match skipped with
     | .done (.returned value) => value.val == status
     | _ => false)
  expectCheck "dropped consumption refused by the same comparison" (!agreesOutcome source out.sites skipped)

/-- The reference driver's located Core refusal (`Reference.slice1OperationRefusal`, which locates
unproven additions and moved reads) is the expected Core refusal (position, locus and reason, with
its binding identity) and agrees with the case's rule and location; a planted wrong location and a
planted wrong binding identity do not. -/
private def checkReferenceRefusal (text : ConcreteSpec.Core.SourceText) (input : Concrete.Stages.Input)
    (out : Surface1.Elaborated) (rule : RuleId) (primary : Conformance.Span) (position : Nat)
    (locus : ConcreteSpec.Admission.Locus) (reason : ConcreteSpec.Admission.Reason) : Concrete.CheckAnswer.Check Unit := do
  let some cause@(.core _ _ _ refusal) := Reference.slice1OperationRefusal out
    | Concrete.CheckAnswer.fail ("expected the reference driver's located Core refusal")
  expectCheck "reference refusal Core position, locus and reason" (decide (refusal = .atPosition position locus reason))
  if let .movedBinding binding := reason then
    expectCheck "planted wrong binding identity refused"
      (!decide (refusal = .atPosition position locus (.movedBinding ⟨binding.id + 1⟩)))
  expectCheck "planted wrong Core position refused"
    (!decide (refusal = .atPosition (position + 1) locus reason))
  expectCheck "reference refusal rule and revision" (decide (cause.rule = rule))
  expectCheck "reference refusal primary location" (atSpan text input cause.primary.surface primary)
  expectCheck "planted wrong primary location refused"
    (!atSpan text input cause.primary.surface { primary with start := primary.start + 1 })

/-- The compiler reference's run of an admitted case: the launcher executes the same Core, and its
observation is the expected exit or abort. -/
private def checkReferenceRun (text : ConcreteSpec.Core.SourceText) (input : Concrete.Stages.Input)
    (parsed : ParsedSource input)
    (out : Surface1.Elaborated) (lowered : Surface1.elaborateChecked parsed.ast = .ok out)
    (expected : Conformance.Expectation) (reference : Option ReferenceExpect) : Concrete.CheckAnswer.Check Unit := do
  if hc : ConcreteSpec.check out.core = true then
    have helab : Surface1.elaborate parsed.ast = some out := congrArg Except.toOption lowered
    have _admission := admitted parsed out helab hc
    pure ()
  else Concrete.CheckAnswer.fail ("expected admission")
  let some component := Reference.Component.ofChecked out.core
    | Concrete.CheckAnswer.fail ("reference launcher refused admission")
  let launcher : Reference.Launcher := ⟨component⟩
  let observed := launcher.run (out.resolveSite input.file.path) (out.core.body.length + 1)
  expectCheck "reference driver executes the same Core" (decide (observed.outcome = coreOutcome out))
  match expected with
  | .returns status =>
    expectCheck "normal exit observation"
      (match observed.observation with
       | some (.returned code stderr) => code.toNat == status && stderr.isEmpty
       | _ => false)
  | .aborts call =>
    let some (.abort site) := reference
      | Concrete.CheckAnswer.fail ("an aborting case needs its expected site")
    let line := text.lineAt call.start
    let column := text.columnAt call.start
    expectCheck "explicit abort observation at the expected site"
      (match observed.observation with
       | some (.trapped 134 .abort observedSite _) => observedSite.id == ⟨site⟩
       | _ => false)
    let some result := Surface1.processResult input.file.path out observed.outcome
      | Concrete.CheckAnswer.fail ("reference abort result has no site")
    expectCheck "abort process result"
      (result.status == 134 && result.stdout.isEmpty &&
        result.stderr.data ==
          s!"concrete: trap: abort at {sourcePath}:{line}:{column} (site {site})\n".toUTF8.data)
  | .refused .. => Concrete.CheckAnswer.fail ("an admitted case expects a refusal")

/-- Run one case: the Lean semantics' verdict (`Case.holds` through the registered front end), then
the compiler reference's agreement where it applies. -/
private def runCase (c : Conformance.Case) : Concrete.CheckAnswer.Check Unit := do
  expectCheck "the Lean semantics gives the expected outcome" (c.holds frontEnd)
  if let .refused rule kind primary related := c.expect then
    let shifted := { primary with start := primary.start + 1 }
    expectCheck "a planted wrong primary location does not hold"
      (!{ c with expect := .refused rule kind shifted related }.holds frontEnd)
    expectCheck "a planted wrong refusal kind does not hold"
      (!{ c with expect := .refused rule (kind ++ "-planted") primary related }.holds frontEnd)
  if let some policy := c.policy then
    expectCheck "a planted extra clause does not hold"
      (!{ c with policy := some { policy with clauses := policy.clauses ++ [ConcreteSpec.Project.Clause.noAlloc] } }.holds frontEnd)
    expectCheck "a planted wrong stack budget does not hold"
      (!{ c with policy := some { policy with maxStackBytes := some (policy.maxStackBytes.getD 0 + 1) } }.holds frontEnd)
    expectCheck "a missing expected policy does not hold" (!{ c with policy := none }.holds frontEnd)
  if c.manifest.isSome && c.policy.isNone && c.refusedRule?.isSome then
    expectCheck "a planted policy on a refused manifest does not hold"
      (!{ c with policy := some ⟨[], none⟩ }.holds frontEnd)
  if let some manifest := c.manifest then
    if (Conformance.decodeManifest manifest).toBool = false then return
  let some input := load c.source | Concrete.CheckAnswer.fail ("source could not be loaded")
  let some parsed := parse input | Concrete.CheckAnswer.fail ("registered front end refused source")
  match hl : Surface1.elaborateChecked parsed.ast with
  | .error _ =>
    expectCheck "only a preparation refusal stops elaboration"
      (match c.expect with
       | .refused rule .. => rule.val == Surface1.structDeclaredRule
       | _ => false)
  | .ok out =>
    let source := Slice1Source.run parsed.ast
    expectCheck "source agrees with Core execution" (agrees source out)
    let text := Conformance.sourceText c.source
    match c.expect with
    | .refused rule kind primary _ =>
      -- The reference driver locates unproven additions and moved reads.
      if kind == "addition-overflow-unproven" || kind == "moved-binding" then
        let some (.refusal position locus reason) := referenceExpect? c.id
          | Concrete.CheckAnswer.fail ("a reference-located refusal needs its expected Core refusal")
        checkReferenceRefusal text input out rule.val primary position locus reason
      if c.id == "first-overflow" then checkOrderControl source out
      if c.id == "use-after-move" then
        expectCheck "source observes the consumed slot" (decide (source = .stuck .movedRead))
        let some base := c.base.bind fun id => Conformance.Slice1.suite.cases.find? (·.id == id)
          | Concrete.CheckAnswer.fail ("use-after-move has no base case")
        let .returns status := base.expect | Concrete.CheckAnswer.fail ("the base case does not return")
        checkMoveControl source out status
    | expected => checkReferenceRun text input parsed out hl expected (referenceExpect? c.id)

/-- The published form's reader refuses malformed records: each control edits one record of the
checked-in text and must be refused. Boundary controls make the same policy edit with a list or
budget the manifest decoder gives, or the same span edit ending at the fixture's last byte, and
must be read, so each refusal is the property it names. -/
private def checkDecoderRefusals (text : String) : Concrete.CheckAnswer.Check Unit := do
  let refused (label : String) (edited : String) : Concrete.CheckAnswer.Check Unit := do
    expectCheck s!"{label}: the edit changes the text" (edited != text)
    expectCheck s!"{label} is refused" (ConcreteChecks.Conformance.decode edited).toBool.not
  let lines := text.splitOn "\n"
  let some first := lines[1]? | Concrete.CheckAnswer.fail ("the suite has no case record")
  let replaceFirst (line : String) : String :=
    "\n".intercalate (lines.set 1 line)
  -- A duplicate key: the parser keeps one, so only the canonical-form check sees it.
  refused "a duplicate key" (replaceFirst ("{\"kind\":\"case\"," ++ (first.drop 1).toString))
  refused "whitespace in a record" (replaceFirst (first.replace "," ", "))
  refused "an unregistered rule on a case" (replaceFirst (first.replace "\"rev\":1" "\"rev\":99"))
  refused "an unknown policy clause"
    (text.replace "\"policy\":{\"clauses\":[]" "\"policy\":{\"clauses\":[\"no-alloc-planted\"]")
  -- Metadata this reader does not read: each edits one header field.
  let some header := lines[0]? | Concrete.CheckAnswer.fail ("the suite has no header")
  let replaceHeader (old new : String) : String :=
    "\n".intercalate (lines.set 0 (header.replace old new))
  refused "an unsupported suite schema"
    (replaceHeader s!"\"suite_schema\":{Conformance.suiteSchema}" "\"suite_schema\":99")
  refused "an unsupported specification version"
    (replaceHeader "\"spec_version\":\"" "\"spec_version\":\"9")
  refused "an unsupported language-rules version"
    (replaceHeader "\"language_rules_version\":\"" "\"language_rules_version\":\"9")
  -- Policy lists: the same edit with distinct clauses in key order is accepted, so each refusal
  -- below is the duplicate, the order or the range alone.
  let budget := "\"policy\":{\"clauses\":[],\"max_stack_bytes\":8388608}"
  let policy (clauses : String) (bytes : String) : String :=
    text.replace budget s!"\"policy\":\{\"clauses\":[{clauses}],\"max_stack_bytes\":{bytes}}"
  let accepted (label : String) (edited : String) : Concrete.CheckAnswer.Check Unit := do
    expectCheck s!"{label}: the edit changes the text" (edited != text)
    expectCheck s!"{label} is read" (ConcreteChecks.Conformance.decode edited).toBool
  accepted "two distinct clauses in key order" (policy "\"no-alloc\",\"no-blocking\"" "8388608")
  accepted "the stack budget ceiling" (policy "" "9223372036854775807")
  accepted "the least stack budget" (policy "" "1")
  refused "a clause listed twice" (policy "\"no-alloc\",\"no-alloc\"" "8388608")
  refused "clauses out of key order" (policy "\"no-blocking\",\"no-alloc\"" "8388608")
  refused "a zero stack budget" (policy "" "0")
  refused "a stack budget above the ceiling" (policy "" "9223372036854775808")
  -- Suite structure (`Suite.wellFormed`), each refusal checked by its message: renaming one
  -- mutant to a sibling's id duplicates it and keeps both one-line edits of their base, and a
  -- span is accepted ending at its fixture's last byte.
  let refusedFor (label fragment : String) (edited : String) : Concrete.CheckAnswer.Check Unit := do
    expectCheck s!"{label}: the edit changes the text" (edited != text)
    match ConcreteChecks.Conformance.decode edited with
    | .error message =>
      expectCheck s!"{label} is refused as {fragment}, not: {message}" (message.contains fragment)
    | .ok _ => expectCheck s!"{label} is refused" false
  let caseLine (id : String) : Concrete.CheckAnswer.Check String := do
    let some line := lines.find? (·.contains s!"\"id\":\"{id}\"")
      | Concrete.CheckAnswer.fail (s!"the {id} record is missing")
    return line
  let replaceLine (old new : String) : String :=
    "\n".intercalate (lines.map fun line => if line == old then new else line)
  let zero ← caseLine "stack-budget-zero"
  refusedFor "a case id listed twice" "listed twice"
    (replaceLine zero (zero.replace "\"id\":\"stack-budget-zero\"" "\"id\":\"policy-alias\""))
  let some overflow := Conformance.Slice1.cases.find? (·.id == "overflow")
    | Concrete.CheckAnswer.fail ("the overflow case is missing")
  let overflowLine ← caseLine "overflow"
  let primary := "\"primary\":{\"file\":\"main.con\",\"start\":31,\"stop\":32}"
  let primaryTo (span : String) : String :=
    replaceLine overflowLine (overflowLine.replace primary s!"\"primary\":{span}")
  let size := overflow.source.utf8ByteSize
  accepted "a span ending at the source's last byte"
    (primaryTo s!"\{\"file\":\"main.con\",\"start\":31,\"stop\":{size}}")
  refusedFor "a span past the source's bytes" "not a range of its fixture's bytes"
    (primaryTo s!"\{\"file\":\"main.con\",\"start\":31,\"stop\":{size + 1}}")
  refusedFor "a manifest span on a case without a manifest" "not a range of its fixture's bytes"
    (primaryTo "{\"file\":\"Concrete.toml\",\"start\":31,\"stop\":32}")
  -- A mutant's base: rebased onto another admitted case one line away it is read, onto one more
  -- lines away or onto no case of the suite it is refused.
  let rebased (base : String) : String :=
    replaceLine overflowLine (overflowLine.replace "\"base\":\"addition\"" s!"\"base\":\"{base}\"")
  accepted "a mutant rebased onto an admitted case one line away" (rebased "zero")
  refusedFor "a mutant rebased onto a case more than one line away" "not a one-line edit"
    (rebased "two-structs")
  refusedFor "a mutant whose base is not in the suite" "not a one-line edit" (rebased "no-such-case")
  refusedFor "a policy on a case without a manifest" "without a manifest states a policy"
    (replaceLine overflowLine (overflowLine.replace "\"policy\":null"
      "\"policy\":{\"clauses\":[],\"max_stack_bytes\":null}"))
  -- A record's rules are its case's `Suite.exercised`: the same rule listed twice is refused.
  let some rule := overflow.refusedRule? | Concrete.CheckAnswer.fail ("the overflow case is not refused")
  let listed := (ConcreteChecks.Conformance.ruleJson rule).compress
  refusedFor "a rule listed twice" "not the rules it exercises"
    (replaceLine overflowLine
      (overflowLine.replace s!"\"rules\":[{listed}]" s!"\"rules\":[{listed},{listed}]"))
  -- A span's ordering, by the span reader alone: the whole-suite check `Case.spanWithin` also
  -- requires it, so only reading the span directly isolates `decodeSpan`'s own check.
  let span (start stop : Nat) : Lean.Json :=
    Lean.Json.mkObj [("file", "main.con"), ("start", start), ("stop", stop)]
  match ConcreteChecks.Conformance.decodeSpan (span 32 31) with
  | .error message =>
    expectCheck s!"a reversed span is refused for its order, not: {message}"
      (message.contains "after it stops")
  | .ok _ => expectCheck "a reversed span is refused" false
  expectCheck "an empty span is read" (ConcreteChecks.Conformance.decodeSpan (span 32 32)).toBool
  -- A listed rule's registration, by the case reader alone: the whole-suite check that a record
  -- lists the rules its case exercises also refuses an unregistered revision, so only reading the
  -- record directly isolates `decodeCase`'s own check. Only the `rules` list is edited; the
  -- expectation keeps its registered rule.
  let unregistered := (ConcreteChecks.Conformance.ruleJson { rule with rev := 99 }).compress
  let caseRecord (line : String) := Lean.Json.parse line >>= ConcreteChecks.Conformance.decodeCase
  let edited := overflowLine.replace s!"\"rules\":[{listed}]" s!"\"rules\":[{unregistered}]"
  expectCheck "the unregistered-rule edit changes only the rules list"
    (edited != overflowLine && edited.replace unregistered listed == overflowLine)
  expectCheck s!"{rule.name}@99 is unregistered" (ConcreteSpec.Core.validateRule { rule with rev := 99 }).isNone
  match caseRecord edited with
  | .error message =>
    expectCheck s!"an unregistered listed rule is refused for its registration, not: {message}"
      (message.contains "unregistered rule")
  | .ok _ => expectCheck "an unregistered listed rule is refused" false
  expectCheck "the unedited record is read" (caseRecord overflowLine).toBool

/-- The rules a list of executed cases' refusals cite. -/
private def cited (cases : List Conformance.Case) : List RuleId :=
  (Conformance.Suite.refusedRules ⟨1, cases⟩)

def run : Concrete.CheckAnswer.Check Unit := do
  let text ← IO.FS.readFile suitePath
  expectCheck "tests/slice1/conformance.jsonl is the export of the Lean suite \
    (regenerate: lake env lean --run scripts/spec/conformance.lean tests/slice1/conformance.jsonl)"
    (text == ConcreteChecks.Conformance.render Conformance.Slice1.suite)
  let (header, records) ← match ConcreteChecks.Conformance.decode text with
    | .ok decoded => pure decoded
    | .error why => Concrete.CheckAnswer.fail s!"tests/slice1/conformance.jsonl does not decode: {why}"
  let spec := ConcreteSpec.Core.specVersion
  expectCheck "suite header" (header == ⟨Conformance.suiteSchema, s!"{spec.major}.{spec.minor}",
    ConcreteSpec.Project.supportedLanguage.canonical, 1, Conformance.Slice1.suite.cases.length⟩)
  let cases := records.map (·.case)
  expectCheck "the published cases are the Lean suite's" (cases == Conformance.Slice1.suite.cases)
  for record in records do
    try runCase record.case
    catch err => Concrete.CheckAnswer.fail (s!"{record.case.id}: {err}")
  -- Every case ran and held, so each refused case's rule was cited by an executed refusal.
  expectCheck "every slice 1 rule is exercised" (Conformance.slice1Missing (cited cases) == [])
  -- A removed exercise is reported: without its one case, the wildcard rule is missing.
  expectCheck "removing linear-wildcard leaves exactly WildcardPermitted@1 unexercised"
    (Conformance.slice1Missing (cited (cases.filter (·.id != "linear-wildcard"))) ==
      [⟨``ConcreteSpec.WildcardPermitted, 1⟩])
  -- Every independent reference expectation names a case that ran.
  expectCheck "every reference expectation names a suite case"
    (referenceExpectations.all fun (id, _) => cases.any (·.id == id))
  checkPolicyDecoder
  checkDecoderRefusals text
  IO.println s!"checked {records.length} slice 1 conformance cases"

end Slice1Corpus

def main (args : List String) : IO UInt32 := Concrete.CheckAnswer.check do
  let [dir] := args | throwThe IO.Error (IO.userError "expected a scratch directory")
  let dir := System.FilePath.mk dir
  Slice1Corpus.run
  -- The split LLVM link inputs are the module bytes `concrete build` writes for each source.
  let host := (← IO.Process.run { cmd := "bash", args := #["scripts/checks/lib/slice0_native.sh", "target"] }).trimAscii.toString
  let some target := Concrete.Backend.LCB.Target.ofName host
    | throwThe IO.Error (IO.userError s!"native helper returned an unknown target: {host}")
  let registered (route : Concrete.Interfaces.Route) (text : String) :
      Except Concrete.Refusal (Concrete.Interfaces.LLVMInput (productionProfile .llvm target Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes)) :=
    loadRun .llvm (production (productionProfile .llvm target Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes)) route "tests/slice0/sum.con" text.toUTF8
  let good ← Concrete.CheckAnswer.accepted "the answer source" Concrete.Refusal.render
    (registered .checked "fn main() -> u8 { return 20 + 22; }\n")
  let trapping ← Concrete.CheckAnswer.accepted "the trap source" Concrete.Refusal.render
    (registered .unchecked "// overflow control\nfn main() -> u8 {\nreturn 250 + 6;\n}\n")
  expectCheck "a refused source has no link inputs"
    (registered .checked "fn main() -> u8 { return 250 + 6; }\n").isOk.not
  -- A malformed BIR carrier gets no link inputs: the registered LLVM emitter refuses it for
  -- `BIR.WF`, while the run's own carrier (well formed, `Driver.carriers_bir_wf`) emits.
  let llvmPasses := production (productionProfile .llvm target Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes)
  let answerInput ← Concrete.CheckAnswer.accepted "the answer source" Concrete.Refusal.render
    (Concrete.Stages.Input.load "tests/slice0/sum.con" "fn main() -> u8 { return 20 + 22; }\n".toUTF8)
  let carriers ← Concrete.CheckAnswer.accepted "the answer source" Concrete.Refusal.render
    ((carriers llvmPasses .checked answerInput.stageSource).mapError (Failure.toRefusal .llvm))
  let emitLLVM := (Concrete.Interfaces.registry llvmPasses).emit.run
  expectCheck "the run's own BIR carrier emits" (emitLLVM carriers.bir).isOk
  let refusedForWF (bir : Concrete.Interfaces.BIR _ (productionProfile .llvm target Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes)) : Bool :=
    match emitLLVM bir with
    | .error (.invalidInput rule) => rule == ⟨``Concrete.Interfaces.BIR.WF, 1⟩
    | _ => false
  expectCheck "malformed BIR (no functions) cannot prepare link inputs"
    (refusedForWF { carriers.bir with functions := [] })
  expectCheck "malformed BIR (no blocks) cannot prepare link inputs"
    (refusedForWF { carriers.bir with functions := List.map (fun (fn, locals, graph) =>
      (fn, locals, ({ graph with blocks := #[] } :
        Concrete.Interfaces.BIRGraph (Concrete.Interfaces.sliceLoweringLanguage ConcreteSpec.StageInterface.slice0)))) carriers.bir.functions })
  -- The link inputs are bound to one registered output by its exact bytes: the pair
  -- `(bytesAt .component, bytesAt .launcher)` at which the LLVM-path premises are stated
  -- (`Premises.RegistryLLVMPremises`). Each output's own pair binds; a pair mixing the two
  -- outputs' modules binds to neither.
  let binds (out : Concrete.Interfaces.LLVMInput (productionProfile .llvm target Concrete.Driver.productionSSAWork Concrete.Driver.productionImageStackBytes))
      (component launcher : ByteArray) : Bool :=
    out.bytesAt .component == component && out.bytesAt .launcher == launcher
  expectCheck "the written launcher and component bind to their output"
    (binds good (good.bytesAt .component) (good.bytesAt .launcher) &&
      binds trapping (trapping.bytesAt .component) (trapping.bytesAt .launcher))
  for out in [good, trapping] do
    expectCheck "planted launcher substitution"
      (!binds out (good.bytesAt .component) (trapping.bytesAt .launcher))
    expectCheck "planted component substitution"
      (!binds out (trapping.bytesAt .component) (good.bytesAt .launcher))
  for (name, inputs) in [("answer", good), ("trap", trapping)] do
    let dest := dir / name
    IO.FS.createDirAll dest
    IO.FS.writeBinFile (dest / "component.ll") (inputs.bytesAt .component)
    IO.FS.writeBinFile (dest / "launcher.ll") (inputs.bytesAt .launcher)
