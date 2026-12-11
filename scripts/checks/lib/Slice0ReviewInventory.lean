import Lean
import ConcreteSpec.Spec.Rules

/-! Validate the reviewed Slice 0 expectations against the source and manifest. -/
namespace Slice0ReviewInventory

open Lean System Std.Internal.Parsec Std.Internal.Parsec.String
set_option autoImplicit false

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

private def parse (text : String) : Except String Json :=
  Parser.run (ws *> json <* eof) text

private def require (condition : Bool) (message : String) : Except String Unit :=
  unless condition do throw message

private def exactKeys (value : Json) (keys : List String) : Bool :=
  match value.getObj? with
  | .error _ => false
  | .ok fields => fields.size == keys.length && keys.all fields.contains

private def string (value : Json) : String := value.getStr?.toOption.getD ""

private def nat (value : Json) : Option Nat :=
  match value with
  | .num ⟨n, 0⟩ => if n >= 0 then some n.toNat else none
  | _ => none

-- Phase labels in the inventory distinguish the source refusal routes that share
-- a rule. The spec registry supplies and bounds the rule identities.
private def syntaxRules := ["encoding/Lexed", "lex/Lexed", "parse/Parsed"]
private def unsupportedRules := ["eligibility/AdmittedProduction", "eligibility/DecimalLiteral",
  "surface/EntryName", "surface/NamedBinding"]
private def checkerRules := ["surface/Returns", "surface/ReachableBody", "surface/ExpectedTypeLiteral",
  "surface/LocalBound", "surface/FreshLocal", "surface/UnreservedLocal", "core/LiteralTyped",
  "core/LocalsUsed"]
private def overflowRule := "core/AdditionFits"
private def digitLimit := 1024
private def atLimit := "review/digits_at_limit.con"
private def overLimit := "review/digits_over_limit.con"
private def scanner := Json.mkObj [("outcome", .str "incomplete"), ("rule", .str "lex/WithinLimit")]

private def ruleName (citation : String) : String :=
  ((citation.splitOn "/")[1]?).getD ""

private def hexDigit (c : Char) : Option Nat :=
  if c.isDigit then some (c.toNat - '0'.toNat)
  else if 'a' <= c.toLower && c.toLower <= 'f' then some (c.toLower.toNat - 'a'.toNat + 10)
  else none

private def hexBytes (chars : List Char) : Option (List UInt8) := do
  match chars with
  | [] => pure []
  | a :: b :: rest => pure (UInt8.ofNat ((← hexDigit a) * 16 + (← hexDigit b)) :: (← hexBytes rest))
  | _ => none

private def agrees (program expect : String) (row : Json) : Bool :=
  let field := row.getObjValD
  let admitted := field "checked" == .str "admit"
  let rule := string (field "rule")
  match expect.splitOn " " with
  | ["exit", status, "-"] | ["llvm", "exit", status, "lcb", "resource", _, _, _] =>
    admitted && (nat (field "exit")).any (fun value => status.toNat? == some value)
  | ["trap", kind, _, stderr] =>
    let trap := (field "first_trap").getObjValD
    let path := (program.drop 4).toString
    let line := s!"concrete: trap: overflow at {path}:{(trap "line").compress}:{(trap "column").compress} (site {(trap "site").compress})\n"
    trap "kind" == .str kind && hexBytes stderr.toList == some line.toUTF8.toList
  | ["refuse", "1", _, citation, _, _] =>
    let cited := (citation.splitOn "@").head!
    !admitted && ruleName rule == (if cited == "STMT-14" then "ReachableBody" else cited)
  | ["pending-refusal", "1", kind] =>
    !admitted && (match kind with
    | "syntax" => syntaxRules.contains rule
    | "unsupported_form" => unsupportedRules.contains rule
    | "checker" => (overflowRule :: checkerRules).contains rule
    | _ => false)
  | _ => false

private def checkRow (name : String) (row : Json) (readSource : IO ByteArray) : ExceptT String IO Unit := do
  let field := row.getObjValD
  let base := ["checked", "unchecked", "value", "exit", "first_trap"]
  let keys := if name == overLimit then "scanner" :: base else base
  if name == overLimit then
    require (fieldWithKey "scanner") s!"{name}: missing scanner cutoff expectation"
    require (field "scanner" == scanner) s!"{name}: invalid scanner cutoff expectation"
  else
    require (!fieldWithKey "scanner") s!"{name}: unexpected scanner cutoff expectation"
  let trap := field "first_trap"
  let rule := field "rule"
  let value := field "value"
  let status := field "exit"
  match string (field "checked"), string (field "unchecked") with
  | "admit", "admit" =>
    require (exactKeys row keys && (nat value).any (· <= 255) && nat status == nat value &&
      trap.isNull) s!"{name}: invalid return expectation"
  | "refuse", "refuse" =>
    require (exactKeys row ("rule" :: keys) &&
      (syntaxRules ++ unsupportedRules ++ checkerRules).contains (string rule) &&
      value.isNull && status.isNull && trap.isNull) s!"{name}: invalid shared refusal expectation"
  | checked, unchecked =>
    require (checked == "refuse" && unchecked == "admit" && exactKeys row ("rule" :: keys) &&
      rule == .str overflowRule && value.isNull && nat status == some 134 &&
      trap.getObj?.isOk) s!"{name}: invalid unchecked trap expectation"
    let raw ← readSource
    let t := fun key => nat (trap.getObjValD key)
    let some start := t "start" | throw s!"{name}: trap span must select one plus byte"
    require (exactKeys trap ["kind", "start", "stop", "line", "column", "site"] &&
      trap.getObjValD "kind" == .str "arithmeticOverflow" &&
      ["line", "column", "site"].all (fun key => (t key).isSome) &&
      t "stop" == some (start + 1) && raw[start]? == some '+'.toUInt8)
      s!"{name}: trap span must select one plus byte"
    let pos := (raw.toList.take start).foldl (fun p b => p.advanceByte b.toNat) ({} : ConcreteSpec.Core.Position)
    require (t "line" == some pos.line && t "column" == some pos.column)
      s!"{name}: trap coordinates disagree with source bytes"
where
  fieldWithKey (key : String) := (row.getObjVal? key).isOk

private partial def sources (root : FilePath) (stem := "") : IO (List String) := do
  let mut names := []
  for entry in ← root.readDir do
    let name := stem ++ entry.fileName
    match (← entry.path.symlinkMetadata).type with
    | .dir => names := names ++ (← sources entry.path (name ++ "/"))
    | .file => if name.endsWith ".con" then names := name :: names
    | .symlink =>
      if name.endsWith ".con" && (← entry.path.metadata.toBaseIO).toOption.any (·.type == .file) then
        names := name :: names
    | .other => pure ()
  return names.mergeSort

private def displayNames (names : List String) : String :=
  "[" ++ String.intercalate ", " (names.map fun name => "'" ++ name ++ "'") ++ "]"

private def check (root : FilePath) (text : String) (manifest : List String) : ExceptT String IO Nat := do
  let data ← parse text
  require (exactKeys data ["spec_revision", "fixtures"])
    "expected exactly spec_revision and fixtures at the top level"
  let revision := string (data.getObjValD "spec_revision")
  require (revision.length >= 9 && revision.length <= 40 &&
    revision.toList.all (fun c => c.isDigit || ('a' <= c && c <= 'f'))) "invalid spec revision"
  let .obj rows := data.getObjValD "fixtures" | throw "fixtures must be an object"
  let names ← sources root
  let missing := names.filter (!rows.contains ·)
  let extra := rows.toList.map Prod.fst |>.filter (!names.contains ·)
  require (missing.isEmpty && extra.isEmpty)
    s!"missing source expectations: {displayNames missing}; missing source files: {displayNames extra}"
  let registered ← ConcreteSpec.Core.slice0Rules.mapM fun entry =>
    match entry.name with
    | .str _ name => pure name
    | _ => throw s!"unexpected Slice 0 rule name: {entry.name}"
  let citations := syntaxRules ++ unsupportedRules ++ checkerRules ++ [overflowRule, "lex/WithinLimit"]
  for citation in citations do
    require (registered.contains (ruleName citation)) s!"unregistered Slice 0 rule: {citation}"
  -- These judgments describe parser progress and aggregate admission. Fixture rows
  -- cite the individual rules that explain their outcomes.
  let covered := citations.map ruleName ++ ["ParserCanStep", "Predictive", "Admitted"]
  for name in registered do
    require (covered.contains name) s!"unclassified Slice 0 rule: {name}"
  for (name, row) in rows.toList do
    let path := root / name
    require ((← path.symlinkMetadata).type == .file) s!"{name}: source must be a regular file"
    checkRow name row (IO.FS.readBinFile path)
  for (name, digits) in [(atLimit, digitLimit), (overLimit, digitLimit + 1)] do
    let raw ← IO.FS.readBinFile (root / name)
    let stem := "fn main() -> u8 { return "
    let suffix := "; }\n"
    let bytes := (raw.toList.drop stem.length).take digits
    require (raw.toList == stem.toUTF8.toList ++ bytes ++ suffix.toUTF8.toList &&
      bytes.length == digits && bytes.head! != '0'.toUInt8 &&
      bytes.all (fun b => '0'.toUInt8 <= b && b <= '9'.toUInt8))
      s!"{name}: expected a decimal return literal with {digits} digits"
  for line in manifest do
    let [_, program, expect] := line.splitOn "\t" | throw "invalid manifest row"
    let stem := "con:tests/slice0/"
    if program.startsWith stem then
      let name := (program.drop stem.length).toString
      require ((rows.get? name).any (agrees program expect))
        s!"{name}: source expectation disagrees with test manifest"
  return rows.size

private def update (value : Json) (fields : List (String × Json)) : Json :=
  .obj (fields.foldl (fun obj (key, item) => obj.insert key item) (value.getObj?.toOption.getD ∅))

private def controls (root : FilePath) (text : String) (manifest : List String) : ExceptT String IO Unit := do
  let rejects (planted diagnostic : String) : ExceptT String IO Unit := do
    require (planted != text) s!"control changed nothing for {diagnostic}"
    match ← (liftM (check root planted manifest).run : ExceptT String IO (Except String Nat)) with
    | .error error =>
      require ((error.splitOn diagnostic).length > 1) s!"control expected {diagnostic}, got {error}"
    | .ok _ => throw s!"control accepted a mutation targeting {diagnostic}"
  let data ← parse text
  let rows := data.getObjValD "fixtures"
  let replace (name : String) (row : Json) :=
    (update data [("fixtures", update rows [(name, row)])]).compress
  let trap (name key : String) (value : Json) :=
    update ((rows.getObjValD name).getObjValD "first_trap") [(key, value)]
  rejects ("{\"fixtures\": {}," ++ (text.trimAsciiStart.drop 1).toString) "duplicate JSON key"
  rejects (update data [("extra", .null)]).compress "expected exactly"
  rejects (update data [("fixtures", .arr #[])]).compress "fixtures must be an object"
  -- Plant raw tokens so JSON serialization cannot normalize the mutation.
  let trapRow := replace "legal_binder_trap.con" (update (rows.getObjValD "legal_binder_trap.con")
    [("exit", .str "integer-token-control")])
  for token in ["134.0", "1.34e2", "134e0", "134E+0", "134.000000000000001", "1e10000000000"] do
    rejects (trapRow.replace "\"integer-token-control\"" token) "expected a plain integer token"
  rejects (text.replace "\"fixtures\"" "\"fixture\\uD800s\"") "unpaired JSON surrogate"
  rejects (text.replace "\"fixtures\"" "\"fixture\\uDC00s\"") "unpaired JSON surrogate"
  let drift := "source expectation disagrees with test manifest"
  for (name, fields, diagnostic) in [
      ("overflow.con", [("first_trap", trap "overflow.con" "column" 999)], "trap coordinates disagree"),
      ("review/arrow_split.con", [("rule", .str "lex/InventedRule")], "invalid shared refusal"),
      ("zero.con", [("exit", .bool false)], "invalid return expectation"),
      ("trap.con", [("first_trap", trap "trap.con" "site" 999)], drift),
      ("after_return.con", [("rule", .str "surface/Returns")], drift),
      ("syntax_error.con", [("rule", .str "surface/Returns")], drift),
      ("lcb_value_limit.con", [("value", 43), ("exit", 43)], drift),
      (overLimit, [("scanner", update scanner [("outcome", .str "refuse")])],
        "invalid scanner cutoff expectation"),
      (atLimit, [("scanner", scanner)], "unexpected scanner cutoff expectation"),
      ("zero.con", [("scanner", scanner)], "unexpected scanner cutoff expectation")] do
    rejects (replace name (update (rows.getObjValD name) fields)) s!"{name}: {diagnostic}"
  let cutoff := (rows.getObjValD overLimit).getObj?.toOption.getD ∅
  rejects (replace overLimit (.obj (cutoff.erase "scanner"))) s!"{overLimit}: missing scanner cutoff expectation"

def run (args : List String) : ExceptT String IO Nat := do
  let [root, inventory, manifest, skip] := args
    | throw "expected source root, inventory, manifest rows and skip-controls flag"
  let some text := String.fromUTF8? (← IO.FS.readBinFile inventory)
    | throw "inventory must be UTF-8"
  let lines := (← IO.FS.readFile manifest).splitOn "\n"
  let rows := if lines.getLast? == some "" then lines.dropLast else lines
  let count ← check root text rows
  unless skip == "1" do controls root text rows
  return count

end Slice0ReviewInventory

def main (args : List String) : IO UInt32 := do
  try
    match ← (Slice0ReviewInventory.run args).run with
    | .ok count =>
      IO.println s!"Slice 0 review inventory covers {count} source fixtures"
      return 0
    | .error error =>
      IO.eprintln s!"Slice 0 review inventory: {error}"
      return 1
  catch error =>
    IO.eprintln s!"Slice 0 review inventory: {error}"
    return 1
