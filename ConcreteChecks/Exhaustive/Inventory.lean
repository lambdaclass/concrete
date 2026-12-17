import Lean.Data.Json
import ConcreteChecks.Exhaustive.Outcome

/-!
# The slice-0 fixture inventory

docs/grammar/slice0-fixtures.json states, for every program under `tests/slice0` and for both routes,
the source result the decisions require: the `Exhaustive.Outcome` a reviewer works out from the
decision record and the bytes of the file. `parse` reads it, strictly: a repeated, missing or unknown
key, a number that is not a plain natural number and an unregistered rule are refused. `Inventory.check`
compares it with the source files, which needs no evaluator: the same files, every place inside its
file with the line and column its offset has, and a named ruling for every expectation the decisions do
not settle.

It runs no part of the compiler and none of the specification's evaluator. Its consumers do:

* `scripts/checks/lib/Slice0ReviewInventory.lean` compares it with the test manifest;
* `Exhaustive.Harness.inventory` compares it with the specification and with both builders.
-/

namespace Exhaustive.Inventory

open Lean Std.Internal.Parsec Std.Internal.Parsec.String
open ConcreteSpec.Core (RuleId slice0Rules)

/-! ## Strict JSON -/

-- Object keys must be checked before insertion because the standard JSON parser
-- overwrites repeated keys. Decode integers without parsing fractions or exponents.
private def number : Parser Json := do
  let sign ← Json.Parser.numSign
  let magnitude ← Json.Parser.nat
  unless ← isEof do
    if ['.', 'e', 'E'].contains (← peek!) then
      fail "expected a plain integer token"
  return .num (JsonNumber.fromInt (sign * magnitude))

private def escapedChar : Parser Char := do
  if (← peek!) != 'u' then return ← Json.Parser.escapedChar
  skip
  let a ← Json.Parser.hexChar
  let b ← Json.Parser.hexChar
  let c ← Json.Parser.hexChar
  let d ← Json.Parser.hexChar
  let value := (a <<< 12) ||| (b <<< 8) ||| (c <<< 4) ||| d
  if value < 0xD800 || value >= 0xE000 then return Char.ofNat value.toNat
  if value < 0xDC00 then
    return ← attempt (Json.Parser.finishSurrogatePair value) <|> fail "unpaired JSON surrogate"
  fail "unpaired JSON surrogate"

private partial def quoted (acc : String := "") : Parser String := do
  let c ← any
  if c == '"' then return acc
  if c == '\\' then return ← quoted (acc.push (← escapedChar))
  if c.val < 0x20 then fail "unexpected character in string"
  quoted (acc.push c)

private def token (c : Char) : Parser Unit := skipChar c *> ws

private partial def json : Parser Json := do
  let value ← match ← peek! with
  | '{' => do
    token '{'
    if (← peek!) == '}' then
      token '}'
      pure (.mkObj [])
    else
      let field := do
        skipChar '"'
        let key ← quoted
        ws
        token ':'
        let value ← json
        pure (key, value)
      let first ← field
      let rest ← many (token ',' *> field)
      token '}'
      let mut fields : Std.TreeMap.Raw String Json := ∅
      for (key, value) in #[first] ++ rest do
        if fields.contains key then fail "duplicate JSON key"
        fields := fields.insert key value
      pure (.obj fields)
  | '[' => do
    token '['
    if (← peek!) == ']' then
      token ']'
      pure (.arr #[])
    else
      let first ← json
      let rest ← many (token ',' *> json)
      token ']'
      pure (.arr (#[first] ++ rest))
  | '"' => skipChar '"' *> (.str <$> quoted)
  | 't' => skipString "true" *> pure (.bool true)
  | 'f' => skipString "false" *> pure (.bool false)
  | 'n' => skipString "null" *> pure .null
  | _ => number
  ws
  return value

private def decodeJson (text : String) : Except String Json :=
  Parser.run (ws *> json <* eof) text

/-! ## Fields -/

private def require (condition : Bool) (message : String) : Except String Unit :=
  unless condition do throw message

/-- The fields of an object that has every key of `required` and no other key but those of `optional`. -/
private def object (what : String) (required : List String) (optional : List String) (value : Json) :
    Except String (String → Json) := do
  let .obj fields := value | throw s!"{what}: expected an object"
  for key in required do require (fields.contains key) s!"{what}: missing {key}"
  for (key, _) in fields.toList do
    require (required.contains key || optional.contains key) s!"{what}: unexpected key {key.quote}"
  return value.getObjValD

private def string (what : String) (value : Json) : Except String String :=
  match value with
  | .str s => return s
  | _ => throw s!"{what}: expected a string"

private def nat (what : String) (value : Json) : Except String Nat :=
  match value with
  | .num ⟨n, 0⟩ => if n ≥ 0 then return n.toNat else throw s!"{what}: expected a natural number"
  | _ => throw s!"{what}: expected a natural number"

/-- The registered slice-0 rule whose short citation is `text`: its name without the namespace, `@` and
its revision. -/
private def rule (what text : String) : Except String RuleId := do
  let named := slice0Rules.filter fun r => r.name.getString! == (text.splitOn "@").head!
  let some found := named.head? | throw s!"{what}: no slice-0 rule is named {text.quote}"
  return { found with rev := ← match text.splitOn "@" with
    | [_, rev] => match rev.toNat? with
      | some n => if toString n == rev then pure n else throw s!"{what}: malformed rule revision {text.quote}"
      | none => throw s!"{what}: malformed rule revision {text.quote}"
    | _ => throw s!"{what}: a rule is cited as NAME@REVISION, not {text.quote}" }

private def placeKeys : List String := ["start", "stop", "line", "column"]

private def place (what : String) (field : String → Json) : Except String Place :=
  return ⟨← nat s!"{what} start" (field "start"), ← nat s!"{what} stop" (field "stop"),
    ← nat s!"{what} line" (field "line"), ← nat s!"{what} column" (field "column")⟩

/-- One of `{"returns": V, "exit": N}`, `{"traps": {"kind", PLACE, "site"}, "exit": N}` and
`{"refuses": {"stage", "rule", PLACE, "required"?}}`, PLACE being `placeKeys`. -/
private def outcome (what : String) (value : Json) : Except String Exhaustive.Outcome := do
  let .obj fields := value | throw s!"{what}: expected an object"
  if fields.contains "returns" then
    let field ← object what ["returns", "exit"] [] value
    return .returns (← nat what (field "returns")) (← nat what (field "exit"))
  if fields.contains "traps" then
    let field ← object what ["traps", "exit"] [] value
    let trap ← object s!"{what} traps" ("kind" :: "site" :: placeKeys) [] (field "traps")
    return .traps (← nat what (field "exit"))
      ⟨← string what (trap "kind"), ← place what trap, ← nat what (trap "site")⟩
  let field ← object what ["refuses"] [] value
  let refused ← object s!"{what} refuses" ("stage" :: "rule" :: placeKeys) ["required"] (field "refuses")
  let name ← string what (refused "stage")
  let some stage := Stage.all.find? (·.render == name) | throw s!"{what}: no stage is named {name.quote}"
  let required ← match refused "required" with
    | .null => pure none
    | slice => some <$> nat what slice
  return .refuses ⟨stage, ← rule what (← string what (refused "rule")), ← place what refused, required⟩

/-! ## The inventory -/

/-- The resource limit at which the compiler's scanner stops, on both routes, before it has an answer
for the program. It is no refusal: the rows of both routes still state the specification's. -/
structure ScannerCutoff where
  rule : RuleId
  limit : Nat
  place : Place

/-- The resource limit at which the LCB backend stops for a program the front end accepts. -/
structure BackendCutoff where
  /-- The backend's name of the resource; `ssa-work-ticks` is the budget of the manifest key. -/
  resource : String
  measured : Nat
  limit : Nat

/-- The route's limit. The unchecked program has a check at every addition, so it can meet another one. -/
structure BackendCutoffs where
  checked : BackendCutoff
  unchecked : BackendCutoff

structure Fixture where
  /-- The path of the program under `tests/slice0`. -/
  name : String
  checked : Exhaustive.Outcome
  unchecked : Exhaustive.Outcome
  /-- The open questions whose ruling can change this row; it records today's behavior. -/
  pending : List String
  scanner : Option ScannerCutoff
  lcb : Option BackendCutoffs

def Fixture.outcome (f : Fixture) : Route → Exhaustive.Outcome
  | .checked => f.checked
  | .unchecked => f.unchecked

end Exhaustive.Inventory

namespace Exhaustive
open Lean Exhaustive.Inventory
open ConcreteSpec.Core (RuleId slice0Rules)

structure Inventory where
  /-- The revision of the specification the expectations were worked out at. -/
  revision : String
  /-- Every open question by name. -/
  rulings : List (String × String)
  fixtures : List Fixture

namespace Inventory

private def fixture (name : String) (value : Json) : Except String Fixture := do
  let field ← object name ["checked", "unchecked"] ["pending", "scanner", "lcb"] value
  let optional {α : Type} (key : String) (read : Json → Except String α) : Except String (Option α) :=
    match field key with
    | .null => return none
    | value => some <$> read value
  return {
    name
    checked := ← outcome s!"{name}: checked" (field "checked")
    unchecked := ← outcome s!"{name}: unchecked" (field "unchecked")
    pending := (← optional "pending" fun value => do
      let .arr names := value | throw s!"{name}: pending: expected an array"
      names.toList.mapM (string s!"{name}: pending")).getD []
    scanner := ← optional "scanner" fun value => do
      let what := s!"{name}: scanner"
      let field ← object what ("rule" :: "limit" :: placeKeys) [] value
      return ⟨← rule what (← string what (field "rule")), ← nat what (field "limit"), ← place what field⟩
    lcb := ← optional "lcb" fun value => do
      let what := s!"{name}: lcb"
      let routes ← object what ["checked", "unchecked"] [] value
      let cutoff (value : Json) : Except String BackendCutoff := do
        let field ← object what ["resource", "measured", "limit"] [] value
        return ⟨← string what (field "resource"), ← nat what (field "measured"), ← nat what (field "limit")⟩
      return ⟨← cutoff (routes "checked"), ← cutoff (routes "unchecked")⟩ }

/-- Read the inventory. This checks its form only; `check` compares it with the source files. -/
def parse (text : String) : Except String Inventory := do
  let field ← object "inventory" ["spec_revision", "pending_rulings", "fixtures"] [] (← decodeJson text)
  let .obj rulings := field "pending_rulings" | throw "pending_rulings must be an object"
  let .obj rows := field "fixtures" | throw "fixtures must be an object"
  return ⟨← string "spec_revision" (field "spec_revision"),
    ← rulings.toList.mapM fun (name, question) => return (name, ← string name question),
    ← rows.toList.mapM fun (name, row) => fixture name row⟩

/-- `value` with the member at `path` replaced by `change` of it (`none`: removed). Controls plant
errors in the inventory's text with it, so that a planted row is read as a written one. -/
def edit (path : List String) (change : Json → Option Json) (value : Json) : Json :=
  match path, value with
  | [key], .obj fields =>
    .obj (match change (value.getObjValD key) with
      | some new => fields.insert key new
      | none => fields.erase key)
  | key :: rest, .obj fields => .obj (fields.insert key (edit rest change (value.getObjValD key)))
  | _, _ => value

/-! ## Agreement with the source files -/

/-- The question that a refusal by `rule` leaves open, whatever the program: where its location is. -/
private def locationQuestion (rule : RuleId) : Option String :=
  [(``ConcreteSpec.Core.Slice0Rules.LocalsUsed, "unused-local"),
    (``ConcreteSpec.Core.Slice0Rules.EntryName, "entry-name"),
    (``ConcreteSpec.Core.Slice0Rules.FreshLocal, "duplicate-binder"),
    (``ConcreteSpec.Core.Slice0Rules.ExpectedTypeLiteral, "suffix"),
    (``ConcreteSpec.Core.Slice0Rules.LiteralTyped, "literal-location")].lookup rule.name

/-- The place of the bytes `start..stop` of `source`. -/
def placeAt (source : ByteArray) (start stop : Nat) : Place :=
  let position := (source.toList.take start).foldl (fun p b => p.advanceByte b.toNat)
    ({} : ConcreteSpec.Core.Position)
  ⟨start, stop, position.line, position.column⟩

private def checkPlace (what : String) (source : ByteArray) (p : Place) : Except String Unit := do
  require (p.start ≤ p.stop && p.stop ≤ source.size) s!"{what}: the span is not in the file"
  let found := placeAt source p.start p.stop
  require (p == found) s!"{what}: byte {p.start} is at {found.line}:{found.column}, not {p.line}:{p.column}"

private def checkOutcome (what : String) (source : ByteArray) : Exhaustive.Outcome → Except String Unit
  | .returns value exit =>
    require (value ≤ 255 && exit == value) s!"{what}: a returned value is a u8 and the exit status"
  | .traps exit trap => do
    checkPlace what source trap.place
    require (exit == 134 && trap.kind == "arithmeticOverflow" && trap.place.stop == trap.place.start + 1 &&
      source[trap.place.start]? == some '+'.toUInt8) s!"{what}: slice 0 traps at a plus, with status 134"
  | .refuses refused => do
    checkPlace what source refused.place
    require (slice0Rules.contains refused.rule)
      s!"{what}: {ruleText refused.rule} is not the registered revision"
    require (refused.required.isSome == (refused.stage == .eligibility))
      s!"{what}: exactly an eligibility refusal has a required slice"

/-- The names of the open questions the row must give, from its expectations and its source. The
decisions number one trap site: the only addition of a program without bindings, 0
(docs/decisions.md#decided-2026-11-28-refusal-precedence). -/
private def questions (f : Fixture) (source : ByteArray) : List String :=
  let ofOutcome : Exhaustive.Outcome → List String
    | .returns .. => []
    | .traps _ trap =>
      if trap.site != 0 || (source.toList.filter (· == '+'.toUInt8)).length > 1 then ["site-number"] else []
    | .refuses refused => (locationQuestion refused.rule).toList
  (ofOutcome f.checked ++ ofOutcome f.unchecked).eraseDups

private def checkFixture (inventory : Inventory) (f : Fixture) (source : ByteArray) : Except String Unit := do
  checkOutcome s!"{f.name}: checked" source f.checked
  checkOutcome s!"{f.name}: unchecked" source f.unchecked
  if let some cutoff := f.scanner then
    checkPlace s!"{f.name}: scanner" source cutoff.place
    require (slice0Rules.contains cutoff.rule)
      s!"{f.name}: scanner: {ruleText cutoff.rule} is not the registered revision"
  for name in f.pending do
    require (inventory.rulings.lookup name).isSome s!"{f.name}: pending names no ruling {name.quote}"
  for name in questions f source do
    require (f.pending.contains name) s!"{f.name}: the expectation depends on the pending ruling {name.quote}"

private partial def sourceNames (root : System.FilePath) (stem := "") : IO (List String) := do
  let mut names := []
  for entry in ← root.readDir do
    let name := stem ++ entry.fileName
    if (← entry.path.symlinkMetadata).type == .dir then
      names := names ++ (← sourceNames entry.path (name ++ "/"))
    else if name.endsWith ".con" then names := name :: names
  return names.mergeSort

/-- Check the inventory against the programs under `root` and return each program's bytes, in the order
of `fixtures`. -/
def check (inventory : Inventory) (root : System.FilePath) : ExceptT String IO (List (Fixture × ByteArray)) := do
  require (inventory.revision.length == 40 &&
    inventory.revision.all (fun c => c.isDigit || ('a' ≤ c && c ≤ 'f'))) "spec_revision is not a commit"
  let names ← sourceNames root
  let rows := inventory.fixtures.map (·.name)
  let missing := names.filter (!rows.contains ·)
  let extra := rows.filter (!names.contains ·)
  require (missing.isEmpty && extra.isEmpty)
    s!"programs without an expectation: {missing}; expectations without a program: {extra}"
  for (name, _) in inventory.rulings do
    require (inventory.fixtures.any (·.pending.contains name)) s!"no row depends on the pending ruling {name.quote}"
  inventory.fixtures.mapM fun f => do
    let path := root / f.name
    require ((← path.symlinkMetadata).type == .file) s!"{f.name}: the program must be a regular file"
    let source ← IO.FS.readBinFile path
    checkFixture inventory f source
    return (f, source)

end Inventory
end Exhaustive
