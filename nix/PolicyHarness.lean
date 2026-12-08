import NativePolicy

open System

namespace Concrete.NativePolicy

/-- Start a qualification harness child, such as the installed CLI or a fixture image. -/
def harnessChild (cmd : FilePath) (args : Array String) (cwd : Option FilePath)
    (env : Array (String × String)) : IO IO.Process.Output :=
  withContext s!"run {commandContext cmd args cwd}" do
    let launcher := cleanEnvironmentLauncher.filter (fun _ => !env.isEmpty)
    IO.Process.output (dispatchArgs cmd (launcher.map FilePath.mk) args cwd env)

end Concrete.NativePolicy
