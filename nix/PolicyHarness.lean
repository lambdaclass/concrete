import NativePolicy

open System

namespace Concrete.NativePolicy

/-- Fail with `message` unless `ok`: the qualification tools' check. -/
def ensure (ok : Bool) (message : String) : IO Unit :=
  unless ok do throw (IO.userError message)

/-- Whether `part` occurs in `s`. -/
def has (s part : String) : Bool := (s.splitOn part).length > 1

/-- Start a qualification harness child, such as the installed CLI or a fixture image. -/
def harnessChild (cmd : FilePath) (args : Array String) (cwd : Option FilePath)
    (env : Array (String × String)) : IO IO.Process.Output :=
  withContext s!"run {commandContext cmd args cwd}" do
    let launcher := cleanEnvironmentLauncher.filter (fun _ => !env.isEmpty)
    IO.Process.output (dispatchArgs cmd (launcher.map FilePath.mk) args cwd env)

end Concrete.NativePolicy
