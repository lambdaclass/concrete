import Concrete.Native.Build
import Concrete.CheckAnswer

/-! Check a published build directory against the build of the source it is given: each backend's
inventory (`<backend>.link.sha256`) must list exactly the plan's files in order (its roots, then
each job's outputs), each root's digest must be the digest of the bytes the selection of the given
source produces (so another program's directory is refused), each listed file on disk must be a
regular file whose SHA-256 is its inventory digest, and each trace record must match its plan step
and the inventory.

Scope: the roots are bound to the given source; the job outputs (the linked executables and other
tool outputs) are bound only to the inventory and the trace, which must agree with each other. A
file replaced on disk while its inventory row is left alone is refused. A file replaced together
with its digest rewritten in both the inventory and the trace is not: this check has no
independent source for a tool output's digest. Binding the outputs to the image is R-0754's. -/

open Lean System Concrete Concrete.Driver Concrete.NativePolicy Concrete.Native

private def digests (text : String) : Except String (List (String × String)) := do
  let entries : List String ← fromJson? (← Json.parse text)
  entries.mapM fun entry => do
    let digest := (entry.takeEnd 64).toString
    let field := (entry.dropEnd 64).toString
    require (validDigest digest && field.endsWith "=" && field.length > 1)
      s!"malformed trace digest: {entry}"
    return ((field.dropEnd 1).toString, digest)

/-- Retain the field boundaries so controls can change a single field of a real published line. -/
private structure PublishedInvocation where
  job : String
  digest : String
  launcher : Option String
  argv : List String
  env : List String
  artifacts : String

private def PublishedInvocation.parse (line : String) : Except String PublishedInvocation := do
  let [header, arguments] := line.splitOn " argv=" | throw "missing argv"
  let [identity, launcher] := header.splitOn " launcher=" | throw "missing launcher"
  let [job, digest] := identity.splitOn " sha256=" | throw "missing executable digest"
  let launcher ← fromJson? (← Json.parse launcher)
  let [argv, tail] := arguments.splitOn " env=" | throw "missing environment"
  let argv ← fromJson? (← Json.parse argv)
  let [env, artifacts] := tail.splitOn " cwd=\".\" inputs=" | throw "missing stage directory or inputs"
  let env ← fromJson? (← Json.parse env)
  return ⟨job, digest, launcher, argv, env, artifacts⟩

private def checkRecord (inventory : List (String × String)) (step : Step)
    (record : PublishedInvocation) : Except String Unit := do
  let role := step.role.name.replace " " "-"
  let (tool, revision) := step.tool
  require (record.job == s!"job {role} tool={tool} revision={revision}") s!"bad identity for {role}"
  let expectedDigest := match step.action with
    | .process job => some job.executable.identity.digest
    | .lowerRuntime .. => hexDigest lcbIdentity.toUTF8
  require (some record.digest == expectedDigest) s!"unexpected executable digest for {role}"
  let expectedLauncher := step.launcher.map fun id => s!"{id.path}={id.digest}"
  require (record.launcher == expectedLauncher) s!"unexpected launcher for {role}"
  require (record.argv == step.arguments) s!"unexpected argv for {role}"
  let expectedEnv := match step.action with
    | .process job => job.env.toList.map fun (key, value) => s!"{key}={value}"
    | .lowerRuntime .. => []
  require (record.env == expectedEnv) s!"unexpected environment for {role}"
  let [inputs, tail] := record.artifacts.splitOn " outputs=" | throw "missing outputs"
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

private def checkControls (inventory : List (String × String)) (step : Step)
    (record : PublishedInvocation) : Except String Unit := do
  let role := step.role.name.replace " " "-"
  let first := if record.digest.startsWith "0" then "1" else "0"
  let wrongDigest := first ++ (record.digest.drop 1).toString
  let launcherDigest := (step.launcher.map (·.digest)).getD record.digest
  let wrongLauncher := some s!"/foreign-launcher={launcherDigest}"
  let wrongEnv := record.env ++ ["CONCRETE_TRACE_CONTROL=1"]
  for (field, altered) in [
      ("executable digest", { record with digest := wrongDigest }),
      ("launcher", { record with launcher := wrongLauncher }),
      ("environment", { record with env := wrongEnv })] do
    match checkRecord inventory step altered with
    | .error reason =>
      require (reason == s!"unexpected {field} for {role}") s!"{field} control: {reason}"
    | .ok () => throw s!"accepted changed {field} for {role}"

/-- The inventory's rows as (file, digest): exactly the plan's files in order, each root with the
digest of the bytes the plan's selection produced for it. -/
private def checkInventory (plan : Plan) (inventory : String) :
    Except String (List (String × String)) := do
  require (inventory.endsWith "\n") "inventory does not end with a newline"
  let files ← ((inventory.splitOn "\n").dropLast).mapM fun line => do
    let [digest, file] := line.splitOn "  " | throw s!"malformed inventory row: {line}"
    require (validDigest digest) s!"malformed inventory digest: {line}"
    return (file, digest)
  let expected := plan.roots.map (·.1.toString) ++
    plan.steps.flatMap fun step => step.outputs.map FilePath.toString
  require (files.map (·.1) == expected) "the inventory does not list exactly the plan's files"
  for (path, bytes) in plan.roots do
    require (files.lookup path.toString == hexDigest bytes)
      s!"{path} is not the file the given source produces"
  return files

/-- The published trace of `backend` against its inventory and the files on disk: a published file
that is absent or not a regular file, a digest that differs, or a trace that does not match, is the
check's verdict; a file that exists but cannot be read is a tool's failure
(`Concrete.CheckAnswer`). -/
private def checkTrace (stage : FilePath) (backend : String) (plan : Plan) :
    Concrete.CheckAnswer.Check Unit := do
  let steps := plan.steps
  for file in [s!"{backend}.trace", s!"{backend}.link.sha256"] do
    Concrete.CheckAnswer.require (← (stage / file).pathExists) s!"missing published {file}"
  let trace ← IO.FS.readFile (stage / s!"{backend}.trace")
  let inventory ← IO.FS.readFile (stage / s!"{backend}.link.sha256")
  let files ← MonadExcept.ofExcept (checkInventory plan inventory)
  for (file, digest) in files do
    let path := stage / file
    let present ← match ← path.symlinkMetadata.toBaseIO with
      | .ok entry => pure (entry.type == .file)
      | .error _ => pure false
    Concrete.CheckAnswer.require present s!"published {file} is absent or not a regular file"
    let (_, actual) ← readWithDigest path false
    Concrete.CheckAnswer.require (actual == some digest) s!"published {file} differs from its inventory digest"
  MonadExcept.ofExcept do
    let lines := (trace.splitOn "\n").dropLast
    require (trace.endsWith "\n" && lines.length == steps.length) s!"bad {backend} job count"
    for (step, line) in steps.zip lines do
      let record ← PublishedInvocation.parse line
      checkRecord files step record
      checkControls files step record

/-- The check: each backend's published directory against the plans of the given source
(`checkTrace`). Its inputs (the arguments, the target and policy the environment names, the plans
the policy selects for the source) are not under check: a missing or unusable one is a tool's
failure, never the check's verdict. -/
def main (args : List String) : IO UInt32 := do
  let [stage, source] := args | throw (IO.userError "expected the published artifact directory and source")
  let some targetName ← IO.getEnv "CONCRETE_NATIVE_TARGET"
    | throw (IO.userError "missing CONCRETE_NATIVE_TARGET")
  let some policyPath ← IO.getEnv "CONCRETE_NATIVE_POLICY"
    | throw (IO.userError "missing CONCRETE_NATIVE_POLICY")
  let target ← IO.ofExcept (Target.decode targetName)
  let p ← loadFromStore target policyPath
  let selection ← IO.ofExcept ((← (selectBuild source none (pure target.lcb) (fun _ => pure ()) (fun _ => pure ())).run).mapError Refusal.render)
  let plans ← IO.ofExcept ((selectionPlans selection p stage).mapError Refusal.render)
  Concrete.CheckAnswer.check do
    for (backend, plan) in plans do
      checkTrace stage backend plan
