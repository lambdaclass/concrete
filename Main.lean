import Concrete.Stages
import Concrete.Premises
import Concrete.Driver.Project
import Concrete.Driver.Registry
import Concrete.Native.Build

open Concrete Concrete.Driver Concrete.NativePolicy System

private def usage : String :=
  "usage: concrete build SOURCE.con -o OUTPUT-DIRECTORY [--backend llvm|lcb] | concrete facts | concrete help"

private def outputTransaction (lib : System.FilePath) (operation : String) (args : Array String) :
    ExceptT Refusal IO String :=
  toolIO operation do
    let result ← IO.Process.output {
      cmd := "python3", args := #["-B", (lib / "slice0_publish.py").toString] ++ args }
    if result.exitCode != 0 then
      throw (IO.userError result.stderr.trimAscii.toString)
    return result.stdout

private def buildNative (lib dir : FilePath) (host : Host) (policy : Policy)
    (selection : Selection) : ExceptT Refusal IO Unit := do
  let plans ← liftExcept (Native.selectionPlans selection policy ".")
  let names := Native.artifactNames plans
  let path ← outputTransaction lib "prepare build outputs" (#["prepare", dir.toString] ++ names)
  let staging := FilePath.mk (path.dropEnd 1 |>.toString)
  try
    Native.buildSelection host policy staging selection
    writeOutput "stdout" IO.getStdout s!"language-rules version {selection.version.canonical}\n"
    discard <| outputTransaction lib "publish build outputs"
      (#["publish", dir.toString, staging.toString] ++ names)
  finally
    try IO.FS.removeDirAll staging catch _ => pure ()

private def requiredEnv (name : String) : IO String := do
  let some value ← IO.getEnv name
    | throw (IO.userError s!"{name} is missing; run concrete in the Nix development shell")
  return value

private def report (refusal : Refusal) : IO UInt32 := do
  match ← (writeOutput "stderr" IO.getStderr (refusal.render.push '\n')).run with
  | .ok () => return refusal.exitCode
  | .error outputFailure => return outputFailure.exitCode

private def build (source dir : System.FilePath) (backend : Option String) :
    ExceptT Refusal IO Unit := do
  let kind : Option Interfaces.BackendKind := backend.bind fun
    | "llvm" => some .llvm | "lcb" => some .lcb | _ => none
  let selectedTarget ← IO.mkRef none
  let selection ← selectBuild source kind do
    let target ← toolIO "detect native target" do
      IO.ofExcept (Target.decode (← requiredEnv "CONCRETE_NATIVE_TARGET"))
    selectedTarget.set (some target)
    return target.lcb
  let some target ← selectedTarget.get | throw (.internal "cannot determine the native target")
  let (host, policy) ← toolIO "load the development native tool policy" do
    let path ← requiredEnv "CONCRETE_NATIVE_POLICY"
    discard (IO.ofExcept (storeRoot path))
    let policy ← IO.ofExcept (decode target (← IO.FS.readFile path))
    verifyFiles policy
    let launcher ← requiredEnv "CONCRETE_NATIVE_LAUNCHER"
    return (⟨if launcher == "-" then none else some (FilePath.mk launcher)⟩, policy)
  let executable ← toolIO "resolve compiler installation" (IO.appPath >>= IO.FS.realPath)
  let some installation := executable.parent >>= (·.parent) >>= (·.parent) >>= (·.parent)
    | throw (.internal "cannot locate the compiler installation")
  buildNative (installation / "scripts/checks/lib") dir host policy selection

def main (args : List String) : IO UInt32 := do
  let result ← try
    match args with
      | ["help"] | ["--help"] => (writeOutput "stdout" IO.getStdout (usage.push '\n')).run
      | ["facts"] =>
        (writeOutput "stdout" IO.getStdout ("\n".intercalate Premises.trustedBaseLines ++ "\n")).run
      | ["build", source, "-o", dir] => (build source dir none).run
      | ["build", source, "-o", dir, "--backend", backend] =>
        if backend == "llvm" || backend == "lcb" then (build source dir (some backend)).run
        else pure (.error (.usageError usage))
      | _ => pure (.error (.usageError usage))
  catch e => pure (.error (.internal (toString e)))
  match result with
  | .ok () => return 0
  | .error e => report e
