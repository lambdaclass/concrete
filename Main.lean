import Concrete.Stages
import Concrete.Premises
import Concrete.Driver.Project
import Concrete.Driver.Registry
import Concrete.Native.Build
import Concrete.Native.VerifyCommand

open Concrete Concrete.Driver Concrete.NativePolicy System

private def usage : String :=
  "usage: concrete build SOURCE.con -o OUTPUT-DIRECTORY [--backend llvm|lcb] | " ++
    "concrete verify OUTPUT-DIRECTORY SOURCE.con | concrete facts | concrete help"

private def requiredEnv (name : String) : IO String := do
  let some value ← IO.getEnv name
    | throw (IO.userError s!"{name} is missing; run concrete in the Nix development shell")
  return value

private def report (refusal : Refusal) : IO UInt32 := do
  match ← (writeOutput "stderr" IO.getStderr (refusal.render.push '\n')).run with
  | .ok () => return refusal.exitCode
  | .error outputFailure => return outputFailure.exitCode

private def detectTarget : ExceptT Refusal IO Target :=
  toolIO "detect native target" do
    IO.ofExcept (Target.decode (← requiredEnv "CONCRETE_NATIVE_TARGET"))

private def loadPolicy (target : Target) : ExceptT Refusal IO Policy :=
  toolIO "load the development native tool policy" do
    let path ← requiredEnv "CONCRETE_NATIVE_POLICY"
    discard (IO.ofExcept (storeRoot path))
    let policy ← IO.ofExcept (decode target (← IO.FS.readFile path))
    verifyFiles policy
    return policy

private def build (source dir : System.FilePath) (backend : Option String) :
    ExceptT Refusal IO Unit := do
  let kind : Option Interfaces.BackendKind := backend.bind fun
    | "llvm" => some .llvm | "lcb" => some .lcb | _ => none
  let selectedTarget ← IO.mkRef none
  let selection ← selectBuild source kind do
    let target ← detectTarget
    selectedTarget.set (some target)
    return target.lcb
  let some target ← selectedTarget.get | throw (.internal "cannot determine the native target")
  let policy ← loadPolicy target
  Native.buildInto policy dir selection (← Native.Library.environment)

/-- `concrete verify DIR SOURCE` at the development shell's target and tool policy: the refusal, if
the verifier refuses the publication. -/
private def verify (dir source : System.FilePath) : ExceptT Refusal IO (Option String) := do
  let target ← detectTarget
  Native.VerifyCommand.verify dir source target.lcb (← loadPolicy target)

/-- Run `concrete verify`: exit 0 when the kernel accepts every backend, 1 with `verify refused: …`
on stderr when the verifier refuses the publication, and a refusal's exit code otherwise. -/
private def verifyMain (dir source : System.FilePath) : IO UInt32 := do
  let result ← try (verify dir source).run catch e => pure (.error (.internal (toString e)))
  match result with
  | .ok none => return 0
  | .ok (some refused) =>
    match ← (writeOutput "stderr" IO.getStderr s!"verify refused: {refused}\n").run with
    | .ok () => return 1
    | .error outputFailure => return outputFailure.exitCode
  | .error e => report e

def main (args : List String) : IO UInt32 := do
  if let ["verify", dir, source] := args then
    return ← verifyMain dir source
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
