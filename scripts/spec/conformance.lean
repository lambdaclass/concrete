-- Writes slice 1's published conformance suite, the export of the authoritative Lean data
-- (ConcreteSpec/Conformance/Slice1.lean). The slice 1 driver check refuses a stale copy.
-- Regenerate: lake env lean --run scripts/spec/conformance.lean tests/slice1/conformance.jsonl
import ConcreteChecks.Conformance.Export

def main (args : List String) : IO Unit := do
  let [path] := args | throw (IO.userError "usage: conformance.lean OUTPUT")
  IO.FS.writeFile path (ConcreteChecks.Conformance.render ConcreteSpec.Conformance.Slice1.suite)
