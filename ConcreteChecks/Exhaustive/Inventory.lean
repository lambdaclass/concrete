import Lean.Data.Json
import ConcreteChecks.Exhaustive.Outcome

/-!
# The slice-0 fixture inventory

docs/grammar/slice0-fixtures.json states, for every program under `tests/slice0` and for both routes,
the source result the decisions require: the `Exhaustive.Outcome` a reviewer works out from the
decision record and the bytes of the file. `parse` reads it, strictly: a repeated, missing or unknown
key, a number that is not a plain natural number, a blank question or reason and an unregistered rule
name are refused. `Inventory.check`
compares it with the source files, which needs no evaluator: the same files, every place inside its
file with the line and column its offset has, every registered slice-0 rule cited by a row or listed
with the reason none cites it, every rule an open question names at its registered revision, and on each
row exactly the open rulings the inventory's own data says
it depends on.

Which questions are open, and which rows depend on one, is data: each entry of `pending_rulings` gives
the question and its `applies`, the properties of a row that make it depend on the answer (`Selector`).
A ruling is entered by removing the question and its markers and, where it changes a result, the rows'
results; no code here or in the consumers names a question.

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

/-- Text a reviewer reads, so it has a letter: an empty or blank string states nothing. -/
private def prose (what : String) (value : Json) : Except String String := do
  let text ← string what value
  require (text.any Char.isAlpha) s!"{what}: the text is blank"
  return text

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

/-- Text of the program that is decided for a later slice, where slice 0 refuses the program as
malformed. -/
structure LaterForm where
  form : String
  /-- The first slice that has the form. -/
  slice : Nat

structure Fixture where
  /-- The path of the program under `tests/slice0`. -/
  name : String
  checked : Exhaustive.Outcome
  unchecked : Exhaustive.Outcome
  /-- The open questions whose ruling can change this row; it records today's behavior. -/
  pending : List String
  /-- On an encoding or lexical refusal, the first byte of the unit the source fails to complete: the
  UTF-8 sequence, scalar, comment or token. Written by hand; only its presence and its order with the
  refusal's place are checked (ISS-0197). -/
  unit : Option Nat
  /-- Written by hand; that a row which needs one has it is not checked (ISS-0197). -/
  later : Option LaterForm
  scanner : Option ScannerCutoff
  lcb : Option BackendCutoffs

/-- A property of a row, as `applies` of an open question names it. -/
inductive Selector where
  /-- `{"rule": R}`: a route refuses the program by `R`. -/
  | rule (rule : RuleId)
  /-- `{"inside_unit": true}`: the refusal is located after the first byte of its `unit`. -/
  | insideUnit
  /-- `{"later_form": true}`: the row has a `later` form. -/
  | laterForm
  /-- `{"trap_site_over": N}`: a route traps with a site number greater than `N`. -/
  | trapSiteOver (bound : Nat)
  /-- `{"trap_pluses_over": N}`: a route traps and the file has more than `N` bytes `+`. -/
  | trapPlusesOver (bound : Nat)

/-- A question the decisions leave open. A row depends on it when one of `applies` holds of the row. -/
structure Ruling where
  name : String
  question : String
  applies : List Selector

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
  rulings : List Ruling
  /-- The registered rules that no row cites, each with the reason. -/
  uncited : List (RuleId × String)
  fixtures : List Fixture

namespace Inventory

private def fixture (name : String) (value : Json) : Except String Fixture := do
  let field ← object name ["checked", "unchecked"] ["pending", "unit", "later", "scanner", "lcb"] value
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
    unit := ← optional "unit" (nat s!"{name}: unit")
    later := ← optional "later" fun value => do
      let what := s!"{name}: later"
      let field ← object what ["form", "slice"] [] value
      return ⟨← string what (field "form"), ← nat what (field "slice")⟩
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

private def selector (what : String) (value : Json) : Except String Selector := do
  let .obj fields := value | throw s!"{what}: expected an object"
  let holds (selector : Selector) : Json → Except String Selector
    | .bool true => return selector
    | _ => throw s!"{what}: expected true"
  match fields.toList with
  | [("rule", r)] => return .rule (← rule what (← string what r))
  | [("inside_unit", v)] => holds .insideUnit v
  | [("later_form", v)] => holds .laterForm v
  | [("trap_site_over", n)] => return .trapSiteOver (← nat what n)
  | [("trap_pluses_over", n)] => return .trapPlusesOver (← nat what n)
  | _ => throw s!"{what}: expected one known property"

private def ruling (name : String) (value : Json) : Except String Ruling := do
  let what := s!"pending_rulings: {name}"
  let field ← object what ["question", "applies"] [] value
  let .arr applies := field "applies" | throw s!"{what}: applies: expected an array"
  return ⟨name, ← prose s!"{what}: question" (field "question"), ← applies.toList.mapM (selector what)⟩

/-- Read the inventory. This checks its form only; `check` compares it with the source files. -/
def parse (text : String) : Except String Inventory := do
  let field ← object "inventory" ["spec_revision", "pending_rulings", "uncited_rules", "fixtures"] [] (← decodeJson text)
  let .obj rulings := field "pending_rulings" | throw "pending_rulings must be an object"
  let .obj uncited := field "uncited_rules" | throw "uncited_rules must be an object"
  let .obj rows := field "fixtures" | throw "fixtures must be an object"
  return ⟨← string "spec_revision" (field "spec_revision"),
    ← rulings.toList.mapM fun (name, value) => ruling name value,
    ← uncited.toList.mapM fun (name, reason) => return (← rule "uncited_rules" name, ← prose s!"uncited_rules: {name}" reason),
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

/-- Whether `selector` holds of the row `f`, whose program is `source`. -/
def Selector.selects (f : Fixture) (source : ByteArray) (selector : Selector) : Bool :=
  [f.checked, f.unchecked].any fun outcome => match selector, outcome with
    | .rule cited, .refuses refused => refused.rule == cited
    | .insideUnit, .refuses refused => f.unit.any (· < refused.place.start)
    | .laterForm, _ => f.later.isSome
    | .trapSiteOver bound, .traps _ trap => bound < trap.site
    | .trapPlusesOver bound, .traps .. => bound < (source.toList.filter (· == '+'.toUInt8)).length
    | _, _ => false

private def checkPending (rulings : List Ruling) (f : Fixture) (source : ByteArray) : Except String Unit := do
  let depends := (rulings.filter (·.applies.any (·.selects f source))).map (·.name)
  for name in depends do
    require (f.pending.contains name) s!"{f.name}: the expectation depends on the pending ruling {name.quote}"
  for name in f.pending do
    require (rulings.any (·.name == name)) s!"{f.name}: pending names no ruling {name.quote}"
    require (depends.contains name) s!"{f.name}: the expectation does not depend on the pending ruling {name.quote}"
  require (f.pending.eraseDups == f.pending) s!"{f.name}: pending repeats a ruling"

private def checkFixture (inventory : Inventory) (f : Fixture) (source : ByteArray) : Except String Unit := do
  checkOutcome s!"{f.name}: checked" source f.checked
  checkOutcome s!"{f.name}: unchecked" source f.unchecked
  let refusals := [f.checked, f.unchecked].filterMap fun
    | .refuses refused => some refused
    | _ => none
  let unread := refusals.filter fun r => [Stage.encoding, .lex].contains r.stage
  require (f.unit.isSome == !unread.isEmpty) s!"{f.name}: exactly an encoding or lexical refusal has a unit"
  require (unread.all fun r => f.unit.all (· ≤ r.place.start)) s!"{f.name}: the unit starts after the refusal"
  if let some later := f.later then
    require (refusals.any fun r => [Stage.lex, .parse].contains r.stage)
      s!"{f.name}: a later form is recorded where the program is refused as malformed"
    require (0 < later.slice && later.form != "" &&
        ((String.fromUTF8? source).any fun text => (text.splitOn later.form).length > 1))
      s!"{f.name}: the later form is not text of the program, or has no later slice"
  if let some cutoff := f.scanner then
    checkPlace s!"{f.name}: scanner" source cutoff.place
    require (slice0Rules.contains cutoff.rule)
      s!"{f.name}: scanner: {ruleText cutoff.rule} is not the registered revision"
  checkPending inventory.rulings f source

/-- A question names the rules its rows cite at their registered revisions: another revision selects no
row, so it would be a condition that never holds. -/
private def checkSelectors (inventory : Inventory) : Except String Unit := do
  for ruling in inventory.rulings do
    for selector in ruling.applies do
      if let .rule cited := selector then
        require (slice0Rules.contains cited)
          s!"pending_rulings: {ruling.name}: {ruleText cited} is not the registered revision"

/-- Every registered slice-0 rule is cited by a row or listed in `uncited_rules`, and not both, so a
newly registered judgment needs a program or a reason. -/
private def checkRules (inventory : Inventory) : Except String Unit := do
  let cited := inventory.fixtures.flatMap fun f =>
    ([f.checked, f.unchecked].filterMap fun
      | .refuses refused => some refused.rule
      | _ => none) ++ (f.scanner.map (·.rule)).toList
  for (rule, _) in inventory.uncited do
    require (slice0Rules.contains rule) s!"uncited_rules: {ruleText rule} is not the registered revision"
    require (!cited.contains rule) s!"uncited_rules: a row cites {ruleText rule}"
  for rule in slice0Rules do
    require (cited.contains rule || inventory.uncited.any (·.1 == rule))
      s!"no row cites the registered rule {ruleText rule}, and uncited_rules gives no reason"

/-- The two programs on either side of the scanner's digit limit. -/
def atLimit : String := "review/digits_at_limit.con"
def overLimit : String := "review/digits_over_limit.con"

/-- Whether `source` is `main` returning one decimal literal of exactly `digits` digits without a
leading zero, and nothing else. -/
def returnsLiteral (digits : Nat) (source : ByteArray) : Bool :=
  -- The braces are escaped: the trust ban reads a string as plain and as interpolated text, and
  -- requires both readings to end together.
  let stem := "fn main() -> u8 \x7b return ".toUTF8.toList
  let literal := (source.toList.drop stem.length).take digits
  source.toList == stem ++ literal ++ "; \x7d\n".toUTF8.toList && literal.length == digits &&
    literal.head? != some '0'.toUInt8 && literal.all fun b => '0'.toUInt8 ≤ b && b ≤ '9'.toUInt8

/-- The limit is the one the row past it records; the programs have that many digits and one more. -/
private def checkBoundary (rows : List (Fixture × ByteArray)) : Except String Unit := do
  let some cutoff := (rows.find? (·.1.name == overLimit)).bind (·.1.scanner)
    | throw s!"{overLimit}: no scanner limit"
  for (name, digits) in [(atLimit, cutoff.limit), (overLimit, cutoff.limit + 1)] do
    require ((rows.find? (·.1.name == name)).any (returnsLiteral digits ·.2))
      s!"{name}: expected a decimal return literal of {digits} digits"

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
  checkRules inventory
  checkSelectors inventory
  let checked ← inventory.fixtures.mapM fun f => do
    let path := root / f.name
    require ((← path.symlinkMetadata).type == .file) s!"{f.name}: the program must be a regular file"
    let source ← IO.FS.readBinFile path
    checkFixture inventory f source
    return (f, source)
  for ruling in inventory.rulings do
    require (inventory.fixtures.any (·.pending.contains ruling.name))
      s!"no row depends on the pending ruling {ruling.name.quote}"
  checkBoundary checked
  return checked

end Inventory
end Exhaustive
