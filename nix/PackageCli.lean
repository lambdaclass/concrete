import Concrete.Native.VerifyImage
import NativePolicy
import PolicyAnchor
import PackageVersion

/-!
# The installed CLI's commands

`run` is the whole installed CLI except the publication step, which it takes as a parameter:
`nix/PackageMain.lean` (the installed `concrete`) passes `Native.buildInto`, and the package's
publication qualification entry point (`nix/PackagePublicationControl.lean`, never installed as
`concrete`) passes `Native.buildIntoControlled`. Both select, build and verify by the same code.
The publication step records receipts against the installed executable's replay environment
(`Native.executableEnvironment`).
-/

open Concrete System NativePolicy

namespace Concrete.PackageCli

/-- The publication step: publish a selection built with a verified policy into a directory,
recording its receipts against a replay environment. -/
abbrev Publish :=
  Policy → FilePath → Driver.Selection → Evidence.Replay.Environment → ExceptT Refusal IO Unit

private def usage : String :=
  "usage: concrete build SOURCE.con -o OUTPUT-DIRECTORY [--backend llvm|lcb] | " ++
    "concrete verify-image SOURCE.con IMAGE CERTIFICATE INVENTORY " ++
    "[--lcb LCB-IMAGE LCB-CERTIFICATE] | concrete facts | " ++
    "concrete check-native-policy | concrete --version | concrete help"

private def installedPolicy : IO Policy := do
  let exe ← IO.appPath >>= IO.FS.realPath
  let some root := exe.parent >>= (·.parent)
    | throw (IO.userError "cannot locate the Concrete installation")
  let target ← IO.ofExcept (Target.decode nativePolicyTarget)
  load target nativePolicyDigest (root / "share/concrete/tool-policy.json")

/-- `concrete build`: the shared selection, then the typed plans through the runner with the
anchored policy, verified before any native job starts. The source phase runs before the policy
is loaded, so a source refusal wins over installation failures. -/
private def build (publish : Publish) (read : IO.Ref FilesRead)
    (source dir : FilePath) (backend : Option Interfaces.BackendKind) : ExceptT Refusal IO Unit := do
  let target ← liftExcept ((Target.decode nativePolicyTarget).mapError Refusal.internal)
  let selection ← Driver.selectBuild source backend (pure target.lcb)
    (fun bytes => read.modify ({ · with manifest := some bytes }))
    (fun input => read.modify ({ · with source := some input.stageSource }))
  let policy ← Driver.toolIO "load the native tool policy" installedPolicy
  Driver.toolIO "verify the native tool policy" (verifyInstalledFiles policy)
  publish policy dir selection (← Native.executableEnvironment)

/-- Refuse a loader override in the environment, before any command runs. -/
private def checkLoader : ExceptT Refusal IO Unit :=
  Driver.toolIO "check loader environment" do
    if nativePolicyTarget == "aarch64-darwin" then
      for name in ["LD_PRELOAD", "DYLD_INSERT_LIBRARIES", "DYLD_LIBRARY_PATH",
          "DYLD_FALLBACK_LIBRARY_PATH", "DYLD_FRAMEWORK_PATH", "DYLD_FALLBACK_FRAMEWORK_PATH",
          "DYLD_VERSIONED_LIBRARY_PATH", "DYLD_VERSIONED_FRAMEWORK_PATH", "DYLD_IMAGE_SUFFIX",
          "DYLD_ROOT_PATH", "DYLD_FORCE_FLAT_NAMESPACE", "DYLD_SHARED_REGION"] do
        if (← IO.getEnv name).isSome then
          throw (IO.userError s!"loader override is present: {name}")

private def dispatch (publish : Publish) (read : IO.Ref FilesRead)
    (args : List String) : ExceptT Refusal IO Unit := do
  checkLoader
  let printLine (s : String) := Driver.writeOutput "stdout" IO.getStdout (s.push '\n')
  match args with
  | ["help"] | ["--help"] => printLine usage
  | ["--version"] => printLine packageVersion
  | ["facts"] => printLine ("\n".intercalate Premises.trustedBaseLines)
  | ["check-native-policy"] =>
    Driver.toolIO "check the native tool policy" (installedPolicy >>= verifyInstalledFiles)
  | ["build", source, "-o", dir] => build publish read source dir none
  | ["build", source, "-o", dir, "--backend", "llvm"] => build publish read source dir (some .llvm)
  | ["build", source, "-o", dir, "--backend", "lcb"] => build publish read source dir (some .lcb)
  | _ => throw (.usageError usage)

/-- The installed CLI with `publish` as its publication step. -/
def run (publish : Publish) (args : List String) : IO UInt32 := do
  let read ← IO.mkRef {}
  -- `concrete verify-image` in compiled code alone: the kernel's check is the development CLI's.
  if let some command := Native.verifyImageCommand
      (fun bytes => read.modify ({ · with manifest := some bytes })) Native.compiledVerdict args then
    let result ← try (do checkLoader; command).run catch e => pure (.error (.internal (toString e)))
    match result with
    | .ok verdict => return ← Native.reportVerdict verdict
    | .error refusal =>
      match ← (Driver.writeOutput "stderr" IO.getStderr ((refusal.renderIn (← read.get)).push '\n')).run with
      | .ok () => return refusal.exitCode
      | .error outputFailure => return outputFailure.exitCode
  let result ← try (dispatch publish read args).run catch e => pure (.error (.internal (toString e)))
  match result with
  | .ok () => return 0
  | .error refusal =>
    -- Rendered against the files `build` read (`Refusal.renderIn`).
    let rendered := refusal.renderIn (← read.get)
    match ← (Driver.writeOutput "stderr" IO.getStderr (rendered.push '\n')).run with
    | .ok () => return refusal.exitCode
    | .error outputFailure => return outputFailure.exitCode

end Concrete.PackageCli
