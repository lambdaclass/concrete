import Concrete.Premises
import Concrete.Native.VerifyImage
import Concrete.Native.VerifyCommand

/-!
# The development CLI's commands

`run` is the whole development CLI (`Main.lean`) except the publication step, which it takes as a
parameter: `Main.lean` passes `Native.buildInto`, and the publication qualification entry point
(`scripts/checks/compiler/publication_control.lean`) passes `Native.buildIntoControlled`. Both entry points therefore
select, build and verify a program by the same code and differ only in the qualification barrier.
The publication step records receipts against the development replay environment
(`Native.Library.environment`). `concrete verify` (`Native.VerifyCommand.verify`) and the kernel's check in
`concrete verify-image` (`Native.VerifyCommand.imageVerdict`) exist in this CLI only. `concrete build`
runs no kernel. The two commands do, unless `--compiled` asks for the same checks in compiled code
(`Native.VerifyCommand.Mode`): the kernel's verdict is the default, so the weaker one is always spelled out.
-/

open System

namespace Concrete.Native.DevCli

open Concrete Concrete.Driver Concrete.NativePolicy

/-- The publication step: publish a selection built with a verified policy into a directory,
recording its receipts against a replay environment. -/
abbrev Publish := Policy → FilePath → Selection → Evidence.Replay.Environment → ExceptT Refusal IO Unit

def usage : String :=
  "usage: concrete build SOURCE.con -o OUTPUT-DIRECTORY [--backend llvm|lcb] | " ++
    "concrete verify [--compiled] OUTPUT-DIRECTORY SOURCE.con | " ++
    "concrete verify-image [--compiled] SOURCE.con IMAGE CERTIFICATE INVENTORY " ++
    "[--lcb LCB-IMAGE LCB-CERTIFICATE] | concrete facts | concrete help"

private def requiredEnv (name : String) : IO String := do
  let some value ← IO.getEnv name
    | throw (IO.userError s!"{name} is missing; run concrete in the Nix development shell")
  return value

/-- Report a refusal, rendered against the files `build` read. -/
private def report (read : FilesRead) (refusal : Refusal) : IO UInt32 := do
  match ← (writeOutput "stderr" IO.getStderr ((refusal.renderIn read).push '\n')).run with
  | .ok () => return refusal.exitCode
  | .error outputFailure => return outputFailure.exitCode

private def detectTarget : ExceptT Refusal IO Target :=
  toolIO "detect native target" do
    IO.ofExcept (Target.decode (← requiredEnv "CONCRETE_NATIVE_TARGET"))

private def loadPolicy (target : Target) : ExceptT Refusal IO Policy :=
  toolIO "load the development native tool policy" do
    let policy ← loadFromStore target (← requiredEnv "CONCRETE_NATIVE_POLICY")
    verifyFiles policy
    return policy

private def build (publish : Publish) (read : IO.Ref FilesRead)
    (source dir : FilePath) (backend : Option String) : ExceptT Refusal IO Unit := do
  let kind : Option Interfaces.BackendKind := backend.bind fun
    | "llvm" => some .llvm | "lcb" => some .lcb | _ => none
  let selectedTarget ← IO.mkRef none
  let selection ← selectBuild source kind
    (do
      let target ← detectTarget
      selectedTarget.set (some target)
      return target.lcb)
    (fun bytes => read.modify ({ · with manifest := some bytes }))
    (fun input => read.modify ({ · with source := some input.stageSource }))
  let some target ← selectedTarget.get | throw (.internal "cannot determine the native target")
  let policy ← loadPolicy target
  publish policy dir selection (← Native.Library.environment)

/-- `concrete verify DIR SOURCE` at the development shell's target and tool policy: the refusal, if
the verifier refuses the publication. -/
private def verify (read : IO.Ref FilesRead) (mode : VerifyCommand.Mode) (dir source : FilePath) :
    ExceptT Refusal IO (Option String) := do
  let target ← detectTarget
  Native.VerifyCommand.verify mode dir source target.lcb (← loadPolicy target)
    (fun bytes => read.modify ({ · with manifest := some bytes }))
    (fun input => read.modify ({ · with source := some input.stageSource }))

/-- Run `concrete verify`: exit 0 when every backend passes every layer of
`Native.VerifyCommand.verify` (the checks by `mode`'s evaluator and the compiled reproduction),
1 with `verify refused: …` on stderr when the verifier refuses the publication, and a refusal's exit
code otherwise. -/
private def verifyMain (mode : VerifyCommand.Mode) (dir source : FilePath) : IO UInt32 := do
  let read ← IO.mkRef {}
  let result ← try (verify read mode dir source).run catch e => pure (.error (.internal (toString e)))
  match result with
  | .ok none => return 0
  | .ok (some refused) =>
    match ← (writeOutput "stderr" IO.getStderr s!"verify refused: {refused}\n").run with
    | .ok () => return 1
    | .error outputFailure => return outputFailure.exitCode
  | .error e => report (← read.get) e

/-- The development CLI with `publish` as its publication step. -/
def run (publish : Publish) (args : List String) : IO UInt32 := do
  let read : IO.Ref FilesRead ← IO.mkRef {}
  let (mode, imageArgs) := match args with
    | "verify-image" :: "--compiled" :: rest => (VerifyCommand.Mode.compiled, "verify-image" :: rest)
    | _ => (.kernel, args)
  if let some command := verifyImageCommand (fun bytes => read.modify ({ · with manifest := some bytes }))
      (VerifyCommand.imageVerdict mode) imageArgs then
    match ← (try command.run catch e => pure (.error (.internal (toString e)))) with
    | .ok verdict => return ← reportVerdict verdict
    | .error e => return ← report (← read.get) e
  match args with
  | ["verify", "--compiled", dir, source] => return ← verifyMain .compiled dir source
  | ["verify", "--compiled", _] => return ← report (← read.get) (.usageError usage)
  | ["verify", dir, source] => return ← verifyMain .kernel dir source
  | _ => pure ()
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
