import ConcreteChecks.Exhaustive.Inventory

/-! Check the slice-0 fixture inventory (`Exhaustive.Inventory`) against the programs and the test
manifest, with controls. `scripts/checks/test_manifest.sh` runs it. Comparing the inventory with the
specification and the compiler needs both built: `slice0_exhaustive.lean inventory` does that. -/
namespace Slice0ReviewInventory

open Lean Exhaustive
set_option autoImplicit false

private def require (condition : Bool) (message : String) : Except String Unit :=
  unless condition do throw message

private def hexDigit (c : Char) : Option Nat :=
  if c.isDigit then some (c.toNat - '0'.toNat)
  else if 'a' <= c && c <= 'f' then some (c.toNat - 'a'.toNat + 10)
  else none

private def hexBytes : List Char → Option (List UInt8)
  | [] => some []
  | a :: b :: rest => do
    return UInt8.ofNat ((← hexDigit a) * 16 + (← hexDigit b)) :: (← hexBytes rest)
  | _ => none

/-- The stages whose refusals the manifest files under each `pending-refusal` kind. -/
private def stagesOf : String → List Stage
  | "syntax" => [.encoding, .lex, .parse]
  | "unsupported_form" => [.eligibility]
  | "checker" => [.surface, .core]
  | _ => []

/-- Whether the manifest row `expect` for the program at `path` and the inventory's row agree. Both
builds of an accepted program are in the row; a trap is the unchecked build's. -/
private def agrees (path expect : String) (f : Inventory.Fixture) : Bool :=
  match expect.splitOn " ", f.checked, f.unchecked with
  | ["exit", status, "-"], .returns _ exit, _ => status == toString exit && f.lcb.isNone
  | ["llvm", "exit", status, "lcb", "resource", resource, limit, measured], .returns _ exit, _ =>
    status == toString exit && f.lcb.any fun cutoff =>
      resource == cutoff.resource && limit == toString cutoff.limit && measured == toString cutoff.measured
  | ["trap", kind, _, stderr], _, .traps _ trap =>
    kind == trap.kind && hexBytes stderr.toList == some (trap.line path).toUTF8.toList
  | ["refuse", "1", _, rule, place, "-"], .refuses r, _ =>
    (rule == s!"{r.rule.name.getString!}@{r.rule.rev}" ||
        -- The manifest cites the statement rule by its decision's name.
        (rule.startsWith "STMT-14" && r.rule.name.getString! == "ReachableBody")) &&
      place == s!"{r.place.start}:{r.place.stop}:{r.place.line}:{r.place.column}"
  | ["pending-refusal", "1", kind], .refuses r, _ => (stagesOf kind).contains r.stage
  | _, _, _ => false

private def check (root : System.FilePath) (text : String) (manifest : List String) : ExceptT String IO Nat := do
  let inventory ← Inventory.parse text
  discard (inventory.check root)
  for line in manifest do
    let [_, program, expect] := line.splitOn "\t" | throw "invalid manifest row"
    let some path := program.dropPrefix? "con:" | continue
    let some name := path.dropPrefix? "tests/slice0/" | continue
    require ((inventory.fixtures.find? (·.name == name.toString)).any (agrees path.toString expect))
      s!"{name}: the expectation disagrees with the test manifest"
  return inventory.fixtures.length

/-- `value` with the member at `path` replaced by `change` of it (`none`: removed). -/
private def edit (path : List String) (change : Json → Option Json) (value : Json) : Json :=
  match path, value with
  | [key], .obj fields =>
    .obj (match change (value.getObjValD key) with
      | some new => fields.insert key new
      | none => fields.erase key)
  | key :: rest, .obj fields => .obj (fields.insert key (edit rest change (value.getObjValD key)))
  | _, _ => value

private def controls (root : System.FilePath) (text : String) (manifest : List String) :
    ExceptT String IO Unit := do
  let rejects (planted diagnostic : String) : ExceptT String IO Unit := do
    require (planted != text) s!"control changed nothing for {diagnostic}"
    match ← (liftM (check root planted manifest).run : ExceptT String IO (Except String Nat)) with
    | .error error => require ((error.splitOn diagnostic).length > 1) s!"control expected {diagnostic}, got {error}"
    | .ok _ => throw s!"control accepted a mutation targeting {diagnostic}"
  let data ← Json.parse text
  let plant (path : List String) (new : Json) := (edit path (fun _ => some new) data).compress
  let remove (path : List String) := (edit path (fun _ => none) data).compress
  -- The reader.
  rejects ("{\"fixtures\": {}," ++ (text.trimAsciiStart.drop 1).toString) "duplicate JSON key"
  rejects (plant ["extra"] .null) "unexpected key \"extra\""
  rejects (plant ["fixtures"] (.arr #[])) "fixtures must be an object"
  -- A planted token is raw text, so that no serialization can normalize it.
  let statusRow := plant ["fixtures", "legal_binder_trap.con", "unchecked", "exit"] (.str "integer-token-control")
  for token in ["134.0", "1.34e2", "134e0", "134E+0", "134.000000000000001", "1e10000000000"] do
    rejects (statusRow.replace "\"integer-token-control\"" token) "expected a plain integer token"
  rejects (text.replace "\"fixtures\"" "\"fixture\\uD800s\"") "unpaired JSON surrogate"
  rejects (text.replace "\"fixtures\"" "\"fixture\\uDC00s\"") "unpaired JSON surrogate"
  let refusal (name : String) := ["fixtures", name, "checked", "refuses"]
  rejects (plant ["fixtures", "zero.con", "checked", "exit"] (.bool false)) "zero.con: checked: expected a natural number"
  rejects (plant (refusal "review/arrow_split.con" ++ ["rule"]) (.str "InventedRule@1")) "no slice-0 rule is named"
  rejects (plant (refusal "review/arrow_split.con" ++ ["rule"]) (.str "Lexed")) "a rule is cited as NAME@REVISION"
  rejects (plant (refusal "review/arrow_split.con" ++ ["stage"]) (.str "lexer")) "no stage is named"
  rejects (remove (refusal "review/arrow_split.con" ++ ["line"])) "missing line"
  -- The programs.
  rejects (remove ["fixtures", "answer.con"]) "programs without an expectation: [answer.con]"
  rejects (plant ["fixtures", "absent.con"] ((data.getObjValD "fixtures").getObjValD "answer.con"))
    "expectations without a program: [absent.con]"
  rejects (plant (refusal "after_return.con" ++ ["column"]) 30) "byte 28 is at 1:29, not 1:30"
  rejects (plant (refusal "after_return.con" ++ ["stop"]) 999) "the span is not in the file"
  rejects (plant (refusal "after_return.con" ++ ["rule"]) (.str "ReachableBody@2")) "is not the registered revision"
  rejects (remove (refusal "multiply.con" ++ ["required"])) "exactly an eligibility refusal has a required slice"
  rejects (plant (refusal "after_return.con" ++ ["required"]) 1) "exactly an eligibility refusal has a required slice"
  rejects (plant ["fixtures", "overflow.con", "unchecked", "exit"] 135) "slice 0 traps at a plus, with status 134"
  rejects (plant ["fixtures", "boundary.con", "unchecked", "exit"] 254) "a returned value is a u8 and the exit status"
  -- The pending rulings.
  for (name, ruling) in [("review/literal_too_large.con", "literal-location"), ("trap.con", "site-number")] do
    rejects (remove ["fixtures", name, "pending"]) s!"{name}: the expectation depends on the pending ruling \"{ruling}\""
  rejects (plant ["fixtures", "zero.con", "pending"] (.arr #[.str "invented"])) "pending names no ruling \"invented\""
  rejects (plant ["pending_rulings", "invented"] (.str "Is this used?")) "no row depends on the pending ruling \"invented\""
  -- The manifest.
  let drift := "the expectation disagrees with the test manifest"
  for (name, path, new) in [
      ("trap.con", ["unchecked", "traps", "site"], (999 : Json)),
      ("after_return.con", ["checked", "refuses", "rule"], .str "Returns@1"),
      ("after_return.con", ["checked", "refuses", "stop"], 36),
      ("syntax_error.con", ["checked", "refuses", "stage"], .str "surface"),
      ("lcb_value_limit.con", ["lcb", "measured"], 1925),
      ("zero.con", ["checked"], json% {"returns": 1, "exit": 1})] do
    rejects (plant (["fixtures", name] ++ path) new) s!"{name}: {drift}"
  rejects (remove ["fixtures", "lcb_value_limit.con", "lcb"]) s!"lcb_value_limit.con: {drift}"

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
