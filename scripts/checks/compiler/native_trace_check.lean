import Concrete.Native.Policy

/-! Check the published diagnostic traces against their stage-file inventories. -/

open Lean System Concrete.NativePolicy

private def digests (text : String) : Except String (List (String × String)) := do
  let entries : List String ← fromJson? (← Json.parse text)
  entries.mapM fun entry => do
    let digest := (entry.takeEnd 64).toString
    let field := (entry.dropEnd 64).toString
    require (validDigest digest && field.endsWith "=" && field.length > 1)
      s!"malformed trace digest: {entry}"
    return ((field.dropEnd 1).toString, digest)

private def checkRecord (inventory : List (String × String)) (role line : String) :
    Except String Unit := do
  let [header, arguments] := line.splitOn " argv=" | throw "missing argv"
  let [identity, launcher] := header.splitOn " launcher=" | throw "missing launcher"
  let [job, digest] := identity.splitOn " sha256=" | throw "missing executable digest"
  require (job.startsWith s!"job {role} tool=" && validDigest digest) s!"bad identity for {role}"
  let _ : Option String ← fromJson? (← Json.parse launcher)
  let [argv, tail] := arguments.splitOn " env=" | throw "missing environment"
  let _ : List String ← fromJson? (← Json.parse argv)
  let [env, tail] := tail.splitOn " cwd=\".\" inputs=" | throw "missing stage directory or inputs"
  let _ : List String ← fromJson? (← Json.parse env)
  let [inputs, tail] := tail.splitOn " outputs=" | throw "missing outputs"
  let [outputs, "0"] := tail.splitOn " exit=" | throw "expected a successful job"
  let inputs ← digests inputs
  let outputs ← digests outputs
  require (!inputs.isEmpty && !outputs.isEmpty) s!"missing inputs or outputs for {role}"
  for (path, bytes) in inputs ++ outputs do
    unless path.startsWith "/nix/store/" do
      require (inventory.lookup path == some bytes) s!"trace digest disagrees with inventory: {path}"

private def checkTrace (stage : FilePath) (backend : String) (roles : List String) : IO Unit := do
  let trace ← IO.FS.readFile (stage / s!"{backend}.trace")
  let inventory ← IO.FS.readFile (stage / s!"{backend}.link.sha256")
  IO.ofExcept do
    let files ← ((inventory.splitOn "\n").dropLast).mapM fun line => do
      let [digest, file] := line.splitOn "  " | throw s!"malformed inventory row: {line}"
      return (file, digest)
    let lines := (trace.splitOn "\n").dropLast
    require (trace.endsWith "\n" && lines.length == roles.length) s!"bad {backend} job count"
    (roles.zip lines).forM fun (role, line) => checkRecord files role line

def main (args : List String) : IO Unit := do
  let [stage] := args | throw (IO.userError "expected the published artifact directory")
  checkTrace stage "llvm" ["LLVM-component-object", "LLVM-launcher-object", "linker"]
  checkTrace stage "lcb" ["body-assembler", "runtime-lowering", "runtime-assembler", "linker"]
