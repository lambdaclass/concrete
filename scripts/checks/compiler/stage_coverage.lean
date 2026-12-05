import Lean.Elab.Command
import Concrete.Premises

open Lean Elab Command Concrete.Premises

/-- Every sealed registry field must have exactly one entry with evidence.
Check names against the kernel environment and the same premise registry as facts. -/
private def checkCoverage (env : Environment) (fields : Array Name)
    (entries : List StageCoverage) : Except String Unit := do
  for field in fields do
    let [entry] := entries.filter (·.field == field)
      | throw s!"{field}: expected exactly one coverage entry"
    if entry.theoremName.isNone && entry.premise.isNone then
      throw s!"{field}: neither a refinement theorem nor a named premise"
    if let some name := entry.theoremName then
      unless (env.find? name).any (·.isTheorem) do
        throw s!"{field}: {name} is not a theorem"
    if let some id := entry.premise then
      unless (all.filter (·.id == id)).length == 1 do
        throw s!"{field}: {id} is not a unique named premise"
  for entry in entries do
    unless fields.contains entry.field do
      throw s!"{entry.field}: no such registry field"

#eval show CommandElabM Unit from do
  let env ← getEnv
  let fields := getStructureFields env ``Concrete.Interfaces.Registry
  match checkCoverage env fields stageCoverage with
  | .error message => throwError message
  | .ok () => pure ()
  let planted := checkCoverage env (fields.push `planted)
    (stageCoverage ++ [{ field := `planted }])
  unless planted == .error "planted: neither a refinement theorem nor a named premise" do
    throwError "stage coverage gate accepted an unclassified stage"
  IO.println "ok   registry stage coverage and planted unclassified stage"
