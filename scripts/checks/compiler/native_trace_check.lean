import Concrete.Native.Build

/-! Check the published diagnostic traces against their stage-file inventories. -/

open Lean System Concrete Concrete.Driver Concrete.NativePolicy Concrete.Native

private def digests (text : String) : Except String (List (String × String)) := do
  let entries : List String ← fromJson? (← Json.parse text)
  entries.mapM fun entry => do
    let digest := (entry.takeEnd 64).toString
    let field := (entry.dropEnd 64).toString
    require (validDigest digest && field.endsWith "=" && field.length > 1)
      s!"malformed trace digest: {entry}"
    return ((field.dropEnd 1).toString, digest)

private def checkRecord (inventory : List (String × String)) (step : Step) (line : String) :
    Except String Unit := do
  let role := step.role.name.replace " " "-"
  let (tool, revision) := step.tool
  let [header, arguments] := line.splitOn " argv=" | throw "missing argv"
  let [identity, launcher] := header.splitOn " launcher=" | throw "missing launcher"
  let [job, digest] := identity.splitOn " sha256=" | throw "missing executable digest"
  require (job == s!"job {role} tool={tool} revision={revision}" && validDigest digest)
    s!"bad identity for {role}"
  let _ : Option String ← fromJson? (← Json.parse launcher)
  let [argv, tail] := arguments.splitOn " env=" | throw "missing environment"
  let argv : List String ← fromJson? (← Json.parse argv)
  require (argv == step.arguments) s!"unexpected argv for {role}"
  let [env, tail] := tail.splitOn " cwd=\".\" inputs=" | throw "missing stage directory or inputs"
  let _ : List String ← fromJson? (← Json.parse env)
  let [inputs, tail] := tail.splitOn " outputs=" | throw "missing outputs"
  let [outputs, "0"] := tail.splitOn " exit=" | throw "expected a successful job"
  let inputs ← digests inputs
  let outputs ← digests outputs
  let localDigest (path : FilePath) : Except String (String × String) := do
    let some digest := inventory.lookup path.toString | throw s!"missing inventory row: {path}"
    return (path.toString, digest)
  let expected ← step.inputs.mapM fun input =>
    match input with
    | .local path => localDigest path
    | .pinned file => pure (file.path.toString, file.digest)
  require (inputs == expected) s!"unexpected ordered inputs for {role}"
  require (outputs == (← step.outputs.mapM localDigest)) s!"unexpected ordered outputs for {role}"

private def checkTrace (stage : FilePath) (backend : String) (steps : List Step) : IO Unit := do
  let trace ← IO.FS.readFile (stage / s!"{backend}.trace")
  let inventory ← IO.FS.readFile (stage / s!"{backend}.link.sha256")
  IO.ofExcept do
    let files ← ((inventory.splitOn "\n").dropLast).mapM fun line => do
      let [digest, file] := line.splitOn "  " | throw s!"malformed inventory row: {line}"
      return (file, digest)
    let lines := (trace.splitOn "\n").dropLast
    require (trace.endsWith "\n" && lines.length == steps.length) s!"bad {backend} job count"
    (steps.zip lines).forM fun (step, line) => checkRecord files step line

def main (args : List String) : IO Unit := do
  let [stage, source] := args | throw (IO.userError "expected the published artifact directory and source")
  let some targetName ← IO.getEnv "CONCRETE_NATIVE_TARGET"
    | throw (IO.userError "missing CONCRETE_NATIVE_TARGET")
  let some policyPath ← IO.getEnv "CONCRETE_NATIVE_POLICY"
    | throw (IO.userError "missing CONCRETE_NATIVE_POLICY")
  let target ← IO.ofExcept (Target.decode targetName)
  let p ← IO.ofExcept (decode target (← IO.FS.readFile policyPath))
  let selection ← IO.ofExcept ((← (selectBuild source none (pure target.lcb)).run).mapError Refusal.render)
  let plans ← IO.ofExcept ((selectionPlans selection p stage).mapError Refusal.render)
  for (backend, plan) in plans do
    checkTrace stage backend plan.steps
