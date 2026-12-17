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
    status == toString exit && f.lcb.any fun ⟨cutoff, _⟩ =>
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

private def controls (root : System.FilePath) (text : String) (manifest : List String) :
    ExceptT String IO Unit := do
  let rejects (planted diagnostic : String) : ExceptT String IO Unit := do
    require (planted != text) s!"control changed nothing for {diagnostic}"
    match ← (liftM (check root planted manifest).run : ExceptT String IO (Except String Nat)) with
    | .error error => require ((error.splitOn diagnostic).length > 1) s!"control expected {diagnostic}, got {error}"
    | .ok _ => throw s!"control accepted a mutation targeting {diagnostic}"
  let data ← Json.parse text
  let plant (path : List String) (new : Json) := (Inventory.edit path (fun _ => some new) data).compress
  let remove (path : List String) := (Inventory.edit path (fun _ => none) data).compress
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
  -- The registered rules.
  rejects (remove ["uncited_rules", "Predictive@1"])
    "no row cites the registered rule ConcreteSpec.Core.Slice0Rules.Predictive@1, and uncited_rules gives no reason"
  rejects (plant ["uncited_rules", "Returns@1"] (.str "unused"))
    "uncited_rules: a row cites ConcreteSpec.Core.Slice0Rules.Returns@1"
  rejects (plant ["uncited_rules", "Predictive@1"] (.str " \n")) "uncited_rules: Predictive@1: the text is blank"
  -- The scanner's boundary: the limit the row records, and one changed program at a time.
  let limited := ["fixtures", Inventory.overLimit, "scanner", "limit"]
  rejects (plant limited 1023) s!"{Inventory.atLimit}: expected a decimal return literal of 1023 digits"
  let some limit := ((← Inventory.parse text).fixtures.findSome? (·.scanner)).map (·.limit)
    | throw "no row has a scanner limit"
  for (name, digits) in [(Inventory.atLimit, limit), (Inventory.overLimit, limit + 1)] do
    let source ← IO.FS.readBinFile (root / name)
    let first := "fn main() -> u8 { return ".utf8ByteSize
    require (Inventory.returnsLiteral digits source) s!"{name}: not the boundary program"
    for (change, wrong) in [("a leading zero", source.set! first '0'.toUInt8),
        ("a separator", source.set! (first + 1) '_'.toUInt8),
        ("one digit more", source.extract 0 first ++ "1".toUTF8 ++ source.extract first source.size),
        ("a comment after it", source ++ "//\n".toUTF8)] do
      require (!Inventory.returnsLiteral digits wrong) s!"control accepted {change} in {name}"
  -- The units and the later forms.
  rejects (remove ["fixtures", "review/shebang.con", "unit"]) "exactly an encoding or lexical refusal has a unit"
  rejects (plant ["fixtures", "after_return.con", "unit"] 0) "exactly an encoding or lexical refusal has a unit"
  rejects (plant ["fixtures", "review/shebang.con", "unit"] 1) "the unit starts after the refusal"
  rejects (plant ["fixtures", "multiply.con", "later"] (json% {"form": "*", "slice": 2}))
    "a later form is recorded where the program is refused as malformed"
  rejects (plant ["fixtures", "syntax_error.con", "later"] (json% {"form": "&", "slice": 2}))
    "the later form is not text of the program"
  -- The pending rulings, whichever are open. One marker alone, removed from each row that has it:
  let inventory ← Inventory.parse text
  for f in inventory.fixtures do
    for name in f.pending do
      let others := Json.arr ((f.pending.filter (· != name)).map Json.str).toArray
      rejects (plant ["fixtures", f.name, "pending"] others)
        s!"{f.name}: the expectation depends on the pending ruling {name.quote}"
  -- A ruling that confirms today's results removes its question and its markers, and nothing else:
  let ratify (data : Json) (name : String) : Json :=
    inventory.fixtures.foldl (init := Inventory.edit ["pending_rulings", name] (fun _ => none) data) fun data f =>
      if !f.pending.contains name then data else
        Inventory.edit ["fixtures", f.name, "pending"] (fun
          | .arr names => some (.arr (names.filter (· != .str name)))
          | other => some other) data
  for ruling in inventory.rulings do
    discard (check root (ratify data ruling.name).compress manifest)
  let settled := inventory.rulings.foldl (fun data ruling => ratify data ruling.name) data
  discard (check root settled.compress manifest)
  -- Each property a question can apply to, on the inventory without open questions: a planted question
  -- demands its marker on a row that has the property.
  let asks (applies : Json) (change : Json → Json) : String :=
    (Inventory.edit ["pending_rulings", "planted"]
      (fun _ => some (.mkObj [("question", .str "Planted?"), ("applies", .arr #[applies])])) (change settled)).compress
  let set (path : List String) (new : Json) := Inventory.edit path (fun _ => some new)
  for (applies, change) in [
      (json% {"rule": "Returns@1"}, id),
      (json% {"inside_unit": true}, set ["fixtures", "review/unicode_space.con", "unit"] 1),
      (json% {"later_form": true}, set ["fixtures", "syntax_error.con", "later"] (json% {"form": "42", "slice": 2})),
      (json% {"trap_site_over": 0}, set ["fixtures", "overflow.con", "unchecked", "traps", "site"] 1),
      (json% {"trap_pluses_over": 1}, id)] do
    rejects (asks applies change) "the expectation depends on the pending ruling \"planted\""
  -- A planted question with the markers it demands is accepted, so each change to it is refused for itself:
  -- a blank text, and beside the rule that selects the rows a revision that is not registered.
  let asked (question : String) (applies : Json) : String :=
    let marked := inventory.fixtures.foldl (init := settled) fun data f => match f.checked with
      | .refuses r => if r.rule.name.getString! == "Returns" then
          set ["fixtures", f.name, "pending"] (.arr #[.str "planted"]) data else data
      | _ => data
    (set ["pending_rulings", "planted"] (.mkObj [("question", .str question), ("applies", applies)]) marked).compress
  let returns := json% [{"rule": "Returns@1"}]
  discard (check root (asked "Planted?" returns) manifest)
  rejects (asked " \n" returns) "pending_rulings: planted: question: the text is blank"
  rejects (asked "Planted?" (json% [{"rule": "Returns@1"}, {"rule": "Returns@99"}]))
    "pending_rulings: planted: ConcreteSpec.Core.Slice0Rules.Returns@99 is not the registered revision"
  rejects (asks (json% {"rule": "LiteralTyped@1", "later_form": true}) id) "expected one known property"
  rejects (asks (json% {"color": "red"}) id) "expected one known property"
  rejects (asks (json% {"rule": "NamedBinding@1"}) id) "no row depends on the pending ruling \"planted\""
  rejects (plant ["fixtures", "zero.con", "pending"] (.arr #[.str "invented"])) "pending names no ruling \"invented\""
  rejects (set ["fixtures", "zero.con", "pending"] (.arr #[.str "planted"])
      (Inventory.edit ["pending_rulings", "planted"]
        (fun _ => some (json% {"question": "Planted?", "applies": []})) settled)).compress
    "zero.con: the expectation does not depend on the pending ruling \"planted\""
  -- The manifest.
  let drift := "the expectation disagrees with the test manifest"
  for (name, path, new) in [
      ("trap.con", ["unchecked", "traps", "site"], (999 : Json)),
      ("after_return.con", ["checked", "refuses", "rule"], .str "Returns@1"),
      ("after_return.con", ["checked", "refuses", "stop"], 36),
      ("syntax_error.con", ["checked", "refuses", "stage"], .str "surface"),
      ("lcb_value_limit.con", ["lcb", "checked", "measured"], 1925),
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
