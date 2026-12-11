import Lean.Data.Json
import ConcreteSpec.Conformance.Slice1

/-! The published form of a conformance suite (R-0425,
docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite, Q4): deterministic, versioned JSONL
derived from the authoritative Lean data (`ConcreteSpec.Conformance`).

Line 1 is the header: `{"kind":"header","suite_schema":…,"spec_version":"MAJOR.MINOR",
"language_rules_version":"MAJOR.MINOR","slice":…,"cases":N}`. Each of the next N lines is one
case: `{"kind":"case","id":…,"base":id|null,"rules":[{"name":…,"rev":…}],"source":…,
"manifest":text|null,"policy":policy|null,"expect":…}`, where `rules` are the rules the case
exercises (`Suite.exercised`), `source` and `manifest` are the exact fixture texts, `policy` is
what an accepted manifest decodes to, `{"clauses":[key…],"max_stack_bytes":n|null}` with each
clause spelled as its `[policy]` key, and `expect` is tagged:
`{"tag":"returns","status":n}`, `{"tag":"aborts","call":span}` or `{"tag":"refused","rule":…,
"kind":…,"primary":span,"related":[{"label":…,"span":span}]}`, a span being
`{"file":"main.con"|"Concrete.toml","start":n,"stop":n}` in bytes. The last line is
`{"end":true}`. Every object is compressed with its keys in sorted order, so the bytes are a
function of the Lean data. `decode` reads the same records back and refuses a line that is not
the canonical compressed form of the record it parses to, which refuses duplicate keys (the parser
keeps one of them), unsorted keys and extra whitespace. -/

namespace ConcreteChecks.Conformance
open Lean
open ConcreteSpec.Conformance
open ConcreteSpec.Core (RuleId RegisteredRule)

def spanJson (s : Span) : Json :=
  Json.mkObj [("file", s.file.name), ("start", s.start), ("stop", s.stop)]

def ruleJson (r : RuleId) : Json :=
  Json.mkObj [("name", toString r.name), ("rev", r.rev)]

def expectJson : Expectation → Json
  | .returns status => Json.mkObj [("tag", "returns"), ("status", status)]
  | .aborts call => Json.mkObj [("tag", "aborts"), ("call", spanJson call)]
  | .refused rule kind primary related =>
    Json.mkObj [("tag", "refused"), ("rule", ruleJson rule.val), ("kind", kind),
      ("primary", spanJson primary),
      ("related", Json.arr (related.map fun r =>
        Json.mkObj [("label", r.label), ("span", spanJson r.span)]).toArray)]

private def optional (value : Option String) : Json := (value.map Json.str).getD Json.null

/-- The clauses a decoded policy can require, each spelled as the `[policy]` key that requires it. -/
def clauseNames : List (String × ConcreteSpec.Project.Clause) :=
  [("no-alloc", .noAlloc), ("no-blocking", .noBlocking), ("no-foreign-calls", .noForeignCalls),
   ("terminates", .terminates), ("stack-bound", .stackBound)]

/-- A clause's spelling. The stack budget is not a decoded clause (`Policy.maxStackBytes` carries
it), so `.maxStackBytes` has no key spelling here and the reader refuses its rendering. -/
def clauseName (clause : ConcreteSpec.Project.Clause) : String :=
  ((clauseNames.find? (·.2 == clause)).map (·.1)).getD s!"unspelled {repr clause}"

def policyJson : Option Policy → Json
  | none => Json.null
  | some p => Json.mkObj [("clauses", Json.arr (p.clauses.map (Json.str ∘ clauseName)).toArray),
      ("max_stack_bytes", (p.maxStackBytes.map (fun n => (n : Json))).getD Json.null)]

def headerJson (suite : Suite) : Json :=
  let spec := ConcreteSpec.Core.specVersion
  Json.mkObj [("kind", "header"), ("suite_schema", suiteSchema),
    ("spec_version", s!"{spec.major}.{spec.minor}"),
    ("language_rules_version", ConcreteSpec.Project.supportedLanguage.canonical),
    ("slice", suite.slice), ("cases", suite.cases.length)]

def caseJson (suite : Suite) (c : Case) : Json :=
  Json.mkObj [("kind", "case"), ("id", c.id), ("base", optional c.base),
    ("rules", Json.arr ((suite.exercised c).map ruleJson).toArray), ("source", c.source),
    ("manifest", optional c.manifest), ("policy", policyJson c.policy),
    ("expect", expectJson c.expect)]

/-- The suite's JSONL bytes. -/
def render (suite : Suite) : String :=
  let lines := [headerJson suite] ++ suite.cases.map (caseJson suite) ++ [Json.mkObj [("end", true)]]
  String.join (lines.map fun line => line.compress ++ "\n")

/-! ### Reading the published form -/

/-- A record's fields must be exactly `names`. -/
private def closed (j : Json) (names : List String) : Except String Unit := do
  let .obj fields := j | throw "expected an object"
  let keys := fields.toArray.toList.map (·.1)
  unless keys.mergeSort == names.mergeSort do throw s!"expected fields {names}, found {keys}"

private def str (j : Json) (key : String) : Except String String := j.getObjValAs? String key
private def nat (j : Json) (key : String) : Except String Nat := j.getObjValAs? Nat key
private def optStr (j : Json) (key : String) : Except String (Option String) := do
  match ← j.getObjVal? key with
  | .null => return none
  | .str s => return some s
  | _ => throw s!"{key}: expected a string or null"

def decodeSpan (j : Json) : Except String Span := do
  closed j ["file", "start", "stop"]
  let file ← match ← str j "file" with
    | "main.con" => pure File.source
    | "Concrete.toml" => pure File.manifest
    | other => throw s!"unknown file {other}"
  let start ← nat j "start"
  let stop ← nat j "stop"
  unless start ≤ stop do throw s!"a span starts at {start} after it stops at {stop}"
  return ⟨file, start, stop⟩

def decodeRule (j : Json) : Except String RuleId := do
  closed j ["name", "rev"]
  let name := (← str j "name").toName
  if name.isAnonymous then throw "empty rule name"
  return ⟨name, ← nat j "rev"⟩

/-- A rule reference the registry knows, at its revision. -/
def registered (rule : RuleId) : Except String RegisteredRule :=
  match ConcreteSpec.Core.validateRule rule with
  | some r => .ok r
  | none => .error s!"unregistered rule {rule.name}@{rule.rev}"

def decodeExpect (j : Json) : Except String Expectation := do
  match ← str j "tag" with
  | "returns" => closed j ["tag", "status"]; return .returns (← nat j "status")
  | "aborts" => closed j ["tag", "call"]; return .aborts (← decodeSpan (← j.getObjVal? "call"))
  | "refused" =>
    closed j ["tag", "rule", "kind", "primary", "related"]
    let rule ← registered (← decodeRule (← j.getObjVal? "rule"))
    let related ← (← (← j.getObjVal? "related").getArr?).toList.mapM fun r => do
      closed r ["label", "span"]
      return (⟨← str r "label", ← decodeSpan (← r.getObjVal? "span")⟩ : Related)
    return .refused rule (← str j "kind") (← decodeSpan (← j.getObjVal? "primary")) related
  | other => throw s!"unknown expectation {other}"

def decodePolicy (j : Json) : Except String (Option Policy) := do
  if j == Json.null then return none
  closed j ["clauses", "max_stack_bytes"]
  let clauses ← (← (← j.getObjVal? "clauses").getArr?).toList.mapM fun c => do
    let name ← c.getStr?
    match clauseNames.lookup name with
    | some clause => pure clause
    | none => throw s!"unknown clause {name}"
  let stack ← match ← j.getObjVal? "max_stack_bytes" with
    | .null => pure none
    | n => some <$> n.getNat?
  return some ⟨clauses, stack⟩

/-- A decoded case and the rules its record lists, each registered at its revision. -/
structure Record where
  case : Case
  rules : List RuleId

def decodeCase (j : Json) : Except String Record := do
  closed j ["kind", "id", "base", "rules", "source", "manifest", "policy", "expect"]
  unless (← str j "kind") == "case" do throw "expected a case record"
  let rules ← (← (← j.getObjVal? "rules").getArr?).toList.mapM fun r => do
    return (← registered (← decodeRule r)).val
  return ⟨⟨← str j "id", ← optStr j "base", ← str j "source", ← optStr j "manifest",
    ← decodePolicy (← j.getObjVal? "policy"), ← decodeExpect (← j.getObjVal? "expect")⟩, rules⟩

/-- The header's fields. -/
structure Header where
  suiteSchema : Nat
  specVersion : String
  languageRulesVersion : String
  slice : Nat
  cases : Nat
  deriving DecidableEq

def decodeHeader (j : Json) : Except String Header := do
  closed j ["kind", "suite_schema", "spec_version", "language_rules_version", "slice", "cases"]
  unless (← str j "kind") == "header" do throw "expected the header record"
  return ⟨← nat j "suite_schema", ← str j "spec_version", ← str j "language_rules_version",
    ← nat j "slice", ← nat j "cases"⟩

/-- Read a suite's JSONL: the header, exactly as many case records as it announces, and the end
record, with nothing after it. -/
def decode (text : String) : Except String (Header × List Record) := do
  let lines := text.splitOn "\n"
  let some (last : String) := lines.getLast? | throw "empty suite"
  unless last.isEmpty do throw "the suite does not end with a newline"
  let records ← (lines.dropLast).mapM fun line => do
    let record ← Json.parse line
    unless record.compress == line do
      throw s!"not the canonical compressed record (duplicate or unsorted keys, or whitespace): {line}"
    return record
  let header :: rest := records | throw "no header"
  let header ← decodeHeader header
  unless rest.length == header.cases + 1 do throw "the case count disagrees with the header"
  unless rest.getLast? == some (Json.mkObj [("end", true)]) do throw "no end record"
  return (header, ← (rest.take header.cases).mapM decodeCase)

end ConcreteChecks.Conformance
