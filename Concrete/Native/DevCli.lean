import Concrete.Premises
import Concrete.Native.VerifyImage

/-!
# The development CLI's commands

`run` is the whole development CLI (`Main.lean`) except the publication step, which it takes as a
parameter: `Main.lean` passes `Native.buildInto`, and the publication qualification entry point
(`scripts/checks/compiler/publication_control.lean`) passes `Native.buildIntoControlled`. Both entry points therefore
select, build and verify a program by the same code and differ only in the qualification barrier.
-/

open System

namespace Concrete.Native.DevCli

open Concrete Concrete.Driver Concrete.NativePolicy

/-- The publication step: publish a selection built with a verified policy into a directory. -/
abbrev Publish := Policy → FilePath → Selection → ExceptT Refusal IO Unit

def usage : String :=
  "usage: concrete build SOURCE.con -o OUTPUT-DIRECTORY [--backend llvm|lcb] | " ++
    "concrete verify-image SOURCE.con IMAGE CERTIFICATE --backend llvm|lcb --route checked|unchecked " ++
    "[--lcb LCB-IMAGE LCB-CERTIFICATE] | concrete facts | concrete help"

private def requiredEnv (name : String) : IO String := do
  let some value ← IO.getEnv name
    | throw (IO.userError s!"{name} is missing; run concrete in the Nix development shell")
  return value

/-- Report a refusal, rendered against the source `build` read, if it read one. -/
private def report (source : Option ConcreteSpec.StageInterface.Source) (refusal : Refusal) :
    IO UInt32 := do
  match ← (writeOutput "stderr" IO.getStderr ((refusal.renderIn source).push '\n')).run with
  | .ok () => return refusal.exitCode
  | .error outputFailure => return outputFailure.exitCode

private def build (publish : Publish) (read : IO.Ref (Option ConcreteSpec.StageInterface.Source))
    (source dir : FilePath) (backend : Option String) : ExceptT Refusal IO Unit := do
  let kind : Option Interfaces.BackendKind := backend.bind fun
    | "llvm" => some .llvm | "lcb" => some .lcb | _ => none
  let selectedTarget ← IO.mkRef none
  let selection ← selectBuild source kind
    (do
      let target ← toolIO "detect native target" do
        IO.ofExcept (Target.decode (← requiredEnv "CONCRETE_NATIVE_TARGET"))
      selectedTarget.set (some target)
      return target.lcb)
    (fun input => read.set (some input.stageSource))
  let some target ← selectedTarget.get | throw (.internal "cannot determine the native target")
  let policy ← toolIO "load the development native tool policy" do
    let policy ← loadFromStore target (← requiredEnv "CONCRETE_NATIVE_POLICY")
    verifyFiles policy
    return policy
  publish policy dir selection

/-- The development CLI with `publish` as its publication step. -/
def run (publish : Publish) (args : List String) : IO UInt32 := do
  match verifyImageCommand usage args with
  | some command =>
    match ← (try command.run catch e => pure (.error (.internal (toString e)))) with
    | .ok verdict => reportVerdict verdict
    | .error e => report none e
  | none =>
  let read ← IO.mkRef none
  let result ← try
    match args with
      | ["help"] | ["--help"] => (writeOutput "stdout" IO.getStdout (usage.push '\n')).run
      | ["facts"] =>
        (writeOutput "stdout" IO.getStdout ("\n".intercalate Premises.trustedBaseLines ++ "\n")).run
      | ["build", source, "-o", dir] => (build publish read source dir none).run
      | ["build", source, "-o", dir, "--backend", backend] =>
        if backend == "llvm" || backend == "lcb" then (build publish read source dir (some backend)).run
        else pure (.error (.usageError usage))
      | _ => pure (.error (.usageError usage))
  catch e => pure (.error (.internal (toString e)))
  match result with
  | .ok () => return 0
  | .error e => report (← read.get) e

end Concrete.Native.DevCli
