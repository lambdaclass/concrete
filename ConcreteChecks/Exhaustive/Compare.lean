import ConcreteChecks.Exhaustive.Expect
import ConcreteChecks.Exhaustive.Inventory

/-!
# The specification against the fixture inventory

`compare` runs the specification (`Exhaustive.specification`) on the bytes of every program of the
inventory, on both routes, and reports each field of a row on which the two differ. The scanner's
resource limit is compared apart from the source result (`scannerCutoff`): a program past the limit
keeps the answer the specification gives it.

`plants` are wrong expectations, each wrong in one field, written into the inventory's text. A plant is
caught when the comparison reports exactly the planted row under exactly the planted field, so no plant
can pass for another's reason. `Exhaustive.Harness.inventory` runs both.
-/

namespace Exhaustive
open Lean
open ConcreteSpec.StageInterface (surfaceFileSpan)

/-- Where programs of the inventory live, relative to the repository and to a build's directory. -/
def fixtureRoot : String := "tests/slice0"

def Inventory.Fixture.path (f : Inventory.Fixture) : String := s!"{fixtureRoot}/{f.name}"

/-- A field on which the specification and the inventory differ. -/
structure Difference where
  fixture : String
  /-- `checked`, `unchecked`, or `scanner` for the scanner's limit. -/
  subject : String
  field : String
  detail : String

def Difference.render (d : Difference) : String := s!"{d.fixture}: {d.subject}: {d.field}: {d.detail}"

/-- Compare the specification with one row. An error is a program the specification gives no answer. -/
def compareFixture (f : Inventory.Fixture) (source : ByteArray) : Except String (List Difference) := do
  let mut found := []
  for route in [Route.checked, .unchecked] do
    let .result outcome stderr ← specification f.path source route
      | throw s!"{f.name}: {route.render}: the specification gives no answer"
    let difference (field detail : String) : Difference := ⟨f.name, route.render, field, detail⟩
    found := found ++ ((f.outcome route).differences outcome).map fun (field, detail) => difference field detail
    -- The decided line, against the bytes the specification's observation writes.
    let line := match outcome with
      | .traps _ trap => trap.line f.path
      | _ => ""
    unless stderr.data == line.toUTF8.data do
      found := found ++ [difference "stderr" s!"expected {line.quote}, found {(String.fromUTF8? stderr).getD "bytes"}"]
  let cutoff := (scannerCutoff (← sourceOf f.path source).2).map fun (limit, span) =>
    (limit, placeOf (surfaceFileSpan span))
  unless cutoff == f.scanner.map fun c => (c.limit, c.place) do
    found := found ++ [⟨f.name, "scanner", "limit", s!"found {cutoff.map fun (limit, at_) => (limit, at_.render)}"⟩]
  return found

/-- Compare the specification with every row. -/
def compare (rows : List (Inventory.Fixture × ByteArray)) : Except String (List Difference) :=
  return (← rows.mapM fun (f, source) => compareFixture f source).flatten

/-- A wrong expectation: the member of the row of `fixture` at `path` becomes `value`, and the
comparison must report `field` of `subject`, and nothing else. -/
structure Plant where
  fixture : String
  subject : String
  field : String
  path : List String
  value : Json

def Plant.text (p : Plant) (inventory : Json) : String :=
  (Inventory.edit ("fixtures" :: p.fixture :: p.path) (fun _ => some p.value) inventory).compress

def plants : List Plant := [
  ⟨"answer.con", "checked", "value", ["checked", "returns"], 43⟩,
  ⟨"answer.con", "unchecked", "exit status", ["unchecked", "exit"], 43⟩,
  ⟨"overflow.con", "unchecked", "exit status", ["unchecked", "exit"], 42⟩,
  ⟨"after_return.con", "checked", "stage", ["checked", "refuses", "stage"], "core"⟩,
  ⟨"after_return.con", "checked", "rule", ["checked", "refuses", "rule"], "Returns@1"⟩,
  ⟨"review/bad_utf8.con", "unchecked", "rule revision", ["unchecked", "refuses", "rule"], "Lexed@1"⟩,
  ⟨"review/wrong_case.con", "checked", "span", ["checked", "refuses", "stop"], 43⟩,
  ⟨"review/eligibility_order.con", "checked", "line", ["checked", "refuses", "line"], 1⟩,
  ⟨"review/nonascii_name.con", "unchecked", "column", ["unchecked", "refuses", "column"], 24⟩,
  -- The witness is the radix, of slice 2; the program needs slice 3.
  ⟨"review/eligibility_order.con", "checked", "required slice", ["checked", "refuses", "required"], 2⟩,
  ⟨"two_site_second_trap.con", "unchecked", "trap span", ["unchecked", "traps", "stop"], 60⟩,
  ⟨"two_site_second_trap.con", "unchecked", "trap line", ["unchecked", "traps", "line"], 2⟩,
  ⟨"review/trap_byte_column.con", "unchecked", "trap column", ["unchecked", "traps", "column"], 20⟩,
  -- The site number alone: the operator and its place stay right.
  ⟨"two_site_second_trap.con", "unchecked", "trap site", ["unchecked", "traps", "site"], 0⟩,
  ⟨"review/literal_too_large.con", "checked", "outcome", ["checked"], json% {"returns": 0, "exit": 0}⟩,
  ⟨"overflow.con", "unchecked", "outcome", ["unchecked"], json% {"returns": 44, "exit": 44}⟩,
  ⟨"review/digits_at_limit.con", "scanner", "limit", ["scanner"],
    json% {"rule": "WithinLimit@1", "limit": 1024, "start": 1048, "stop": 1049, "line": 1, "column": 1049}⟩,
  ⟨"review/digits_over_limit.con", "scanner", "limit", ["scanner", "start"], 1048⟩]

/-- Whether the comparison catches `p` for its own reason, or what it did instead. `rows` are the
inventory's, with each program's bytes. -/
def Plant.caught (p : Plant) (inventory : Json) (rows : List (Inventory.Fixture × ByteArray)) :
    Except String Unit := do
  let planted ← Inventory.parse (p.text inventory)
  let sources := rows.map fun (f, source) => (f.name, source)
  let found ← compare (← planted.fixtures.mapM fun f => do
    let some source := sources.lookup f.name | throw s!"{f.name}: no program"
    return (f, source))
  match found with
  | [d] =>
    unless d.fixture == p.fixture && d.subject == p.subject && d.field == p.field do
      throw s!"reported as {d.render}"
  | [] => throw "not reported"
  | several => throw s!"reported as {several.map Difference.render}"

end Exhaustive
